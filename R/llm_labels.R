#' Ask an LLM to label one or more sets of items
#'
#' Sends the items of one or more scales to an LLM (through `ellmer`) and asks
#' for a short label (2 to 4 words) and a definition for each set, based only
#' on the item content.
#'
#' With one item set (e.g. the items of two merged jangle scales) the model
#' names the construct the items measure. With two or more sets (e.g. a jingle
#' pair) the model writes a label for each set that is close to its own items
#' and clearly different from the other set(s). `current_labels` tells the
#' model which labels were too similar.
#'
#' @param item_sets List of character vectors, one per scale, with the item
#'   texts.
#' @param current_labels Optional character vector, one per item set, with the
#'   current label (and definition) of each scale. Used for the contrast
#'   prompt.
#' @param provider One of `"openai"`, `"anthropic"`, `"google"`,
#'   `"deepseek"`. Selects the `ellmer::chat_*()` constructor.
#' @param model Model name passed to the provider, e.g. `"gpt-4.1-mini"`,
#'   `"claude-sonnet-4-5"`, `"gemini-2.5-flash"`.
#' @param chat_args Named list of extra arguments for the `ellmer::chat_*()`
#'   constructor, e.g. `list(params = ellmer::params(temperature = 0))`.
#' @param min_words,max_words Suggested length of the definition.
#' @param template Optional definition template (see
#'   [harmonize_definitions()]). When given, the definitions follow it and the
#'   template's own length and wording rules replace `min_words`/`max_words`.
#' @param cache_dir Optional folder. When given, each answer is saved there and
#'   reused when the same prompt is sent to the same model again.
#' @param max_retries Number of attempts before giving up.
#'
#' @return Tibble with one row per item set: `set`, `label`, `definition`.
#'   The prompt is stored in the `"prompt"` attribute.
#'
#' @examples
#' \dontrun{
#' llm_label_items(
#'   list(c("Is fascinated by art, music, or literature",
#'          "Values art and beauty")),
#'   provider = "openai", model = "gpt-4.1-mini"
#' )
#' }
#' @export
llm_label_items <- function(
    item_sets,
    current_labels = NULL,
    provider = c("openai", "anthropic", "google", "deepseek"),
    model = "gpt-4.1-mini",
    chat_args = list(),
    min_words = 12,
    max_words = 60,
    template = NULL,
    cache_dir = NULL,
    max_retries = 3) {

  provider <- match.arg(provider)
  if (!is.list(item_sets) || length(item_sets) == 0) {
    stop("`item_sets` must be a non-empty list of character vectors.", call. = FALSE)
  }

  prompt <- embeddcv_label_prompt(item_sets, current_labels, min_words, max_words, template)

  # one field per item set, so the model must return exactly one label each
  scale_type <- ellmer::type_object(
    label = ellmer::type_string("Short label, 2 to 4 words."),
    definition = ellmer::type_string("Definition of the construct.")
  )
  type <- do.call(ellmer::type_object, stats::setNames(
    rep(list(scale_type), length(item_sets)), paste0("scale_", seq_along(item_sets))))

  res <- embeddcv_llm_structured(prompt, type, provider, model, chat_args,
                                 cache_dir, max_retries)
  if (is.data.frame(res)) return(res)   # cache written by embeddcv <= 0.2.0

  out <- dplyr::tibble(
    set = seq_along(item_sets),
    label = unname(vapply(res, function(r) as.character(r$label), character(1))),
    definition = unname(vapply(res, function(r) as.character(r$definition), character(1)))
  )
  attr(out, "prompt") <- prompt
  out
}

# One structured LLM call through ellmer, with retries and an optional cache
# keyed by prompt, schema, provider, model and chat_args.
embeddcv_llm_structured <- function(prompt, type, provider, model, chat_args = list(),
                                    cache_dir = NULL, max_retries = 3) {
  if (!requireNamespace("ellmer", quietly = TRUE)) {
    stop("Package `ellmer` is required. Install it with install.packages(\"ellmer\").",
         call. = FALSE)
  }

  cache_file <- NULL
  if (!is.null(cache_dir)) {
    dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
    key <- rlang::hash(list(prompt, provider, model, chat_args))
    cache_file <- file.path(cache_dir, paste0("llm_", key, ".rds"))
    if (file.exists(cache_file)) return(readRDS(cache_file))
  }

  constructor <- switch(provider,
    openai    = ellmer::chat_openai,
    anthropic = ellmer::chat_anthropic,
    google    = ellmer::chat_google_gemini,
    deepseek  = ellmer::chat_deepseek,
    stop("Unknown provider: ", provider, call. = FALSE)
  )
  chat <- do.call(constructor, c(list(model = model, echo = "none"), chat_args))

  res <- NULL
  for (attempt in seq_len(max_retries)) {
    res <- tryCatch(
      chat$clone()$chat_structured(prompt, type = type),
      error = function(e) {
        message("LLM call failed (attempt ", attempt, "): ", conditionMessage(e))
        NULL
      }
    )
    if (!is.null(res)) break
    Sys.sleep(2^attempt)
  }
  if (is.null(res)) {
    stop("The LLM call failed after ", max_retries, " attempts.", call. = FALSE)
  }
  if (!is.null(cache_file)) saveRDS(res, cache_file)
  res
}

embeddcv_label_prompt <- function(item_sets, current_labels, min_words, max_words,
                                  template = NULL) {
  k <- length(item_sets)

  task <- if (k == 1) {
    paste0(
      "Below are the items of a psychological scale. Write a short label ",
      "(2 to 4 words) and a definition of the construct these items measure."
    )
  } else {
    paste0(
      "Below are the items of ", k, " psychological scales. Their current labels ",
      "are too similar, but their items measure different content. For each ",
      "scale, write a new short label (2 to 4 words) and a definition that ",
      "describe its own items closely and clearly distinguish it from the ",
      "other scale", if (k > 2) "s", ". Answer scale_1 for Scale 1, scale_2 for ",
      "Scale 2, and so on."
    )
  }

  rules <- paste0(
    "Rules:\n",
    "- Base the label and definition only on the content of the items.\n",
    "- Some items are reverse-keyed (they describe the opposite pole); name ",
    "the construct by its positive pole.\n",
    if (is.null(template)) paste0(
      "- The definition should have ", min_words, " to ", max_words, " words; ",
      "use more only if the content really needs it.\n",
      "- Do not open the definition with generic phrases such as 'Tendency to' ",
      "or 'Propensity to'; state the distinctive content directly.\n"),
    "- Do not repeat the label in the definition, and do not mention the ",
    "items or the scale itself."
  )
  if (!is.null(template)) {
    rules <- paste0(rules, "\n- Write the definition following this template:\n", template)
  }

  blocks <- vapply(seq_len(k), function(i) {
    head <- if (k == 1) "Items:" else paste0("Scale ", i, ":")
    if (!is.null(current_labels)) {
      head <- paste0(head, "\nCurrent label: ", current_labels[[i]], "\nItems:")
    }
    paste0(head, "\n", paste0("- ", item_sets[[i]], collapse = "\n"))
  }, character(1))

  paste(task, rules, paste(blocks, collapse = "\n\n"), sep = "\n\n")
}

# Embed texts with `embed_fun`, cached in `cache_dir` when given.
embeddcv_cached_embed <- function(text, embed_fun, cache_dir = NULL) {
  text <- unname(as.character(text))
  if (is.null(cache_dir)) return(as.matrix(embed_fun(text)))
  dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
  path <- file.path(cache_dir, paste0("emb_", rlang::hash(text), ".rds"))
  if (file.exists(path)) return(readRDS(path))
  emb <- as.matrix(embed_fun(text))
  saveRDS(emb, path)
  emb
}
