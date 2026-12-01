#' Default template for scale definitions
#'
#' A template for definitions of psychological (trait) scales, following
#' common recommendations for construct definitions (Podsakoff, MacKenzie &
#' Podsakoff, 2016; Clark & Watson, 2019): name the core attribute, describe
#' its manifestations concretely, give both poles, and keep causes, outcomes
#' and correlates out of the definition. The high/low description stays close
#' to how items are written (what people typically think, feel and do).
#'
#' @return A character string, the template used by [harmonize_text()] with
#'   `type = "definition"` and, optionally, by [label_clusters()] and
#'   [scale_clusters()].
#'
#' @references
#' Podsakoff, P. M., MacKenzie, S. B., & Podsakoff, N. P. (2016).
#' Recommendations for creating better concept definitions in the
#' organizational, behavioral, and social sciences. Organizational Research
#' Methods, 19(2), 159-203. https://doi.org/10.1177/1094428115624965
#'
#' Clark, L. A., & Watson, D. (2019). Constructing validity: New developments
#' in creating objective measuring instruments. Psychological Assessment,
#' 31(12), 1412-1427. https://doi.org/10.1037/pas0000626
#'
#' @seealso [item_template()]
#' @examples
#' cat(definition_template())
#' @export
definition_template <- function() {
  paste(
    "Individual differences in <core attribute, named by its high pole>.",
    "People high on it <two or three characteristic thoughts, feelings or behaviours,",
    "stated concretely as they show up in everyday situations>;",
    "people low on it <the opposite pattern>.",
    "",
    "- One or two sentences, 30 to 60 words.",
    "- Describe a stable tendency (how people usually are), not a single act or a state.",
    "- Concrete, observable manifestations, in plain language, close to how questionnaire items are phrased.",
    "- No causes, consequences, correlates or examples of measures.",
    "- Do not name the scale, the test or the label.",
    sep = "\n"
  )
}

#' Default template for self-report items
#'
#' A template for items of self-report questionnaires of psychological
#' characteristics (personality, interests, values, attitudes): one short
#' first-person statement in the present tense. Instruments differ in item
#' format (adjectives such as "Talkative", fragments such as "Make friends
#' easily", third-person stems such as "Is outgoing, sociable", or frames such
#' as "I tend to ..."). Rewriting all items in one form removes these
#' differences, which embedding models otherwise pick up as similarity.
#'
#' @return A character string, the template used by [harmonize_text()] with
#'   `type = "item"`.
#' @seealso [definition_template()]
#' @examples
#' cat(item_template())
#' @export
item_template <- function() {
  paste(
    "I <verb phrase: what the person typically thinks, feels or does>.",
    "",
    "- One sentence in the first person singular and the present tense, usually starting with \"I\"",
    "  (keep another first-person form when starting with \"I\" would change the meaning).",
    "- A plain declarative statement: no questions, no lists of adjectives, no sentence fragments.",
    "- Plain, everyday words.",
    "- About as long as the original item; no longer than 20 words.",
    sep = "\n"
  )
}

#' Harmonize item or definition text with an LLM
#'
#' Asks an LLM to rewrite each text so that it follows a common template,
#' keeping its psychological meaning. Texts that already follow the template
#' are returned with minimal changes. Use it as a preparation step, before the
#' texts are embedded.
#'
#' Embedding models encode form as well as content: items or definitions that
#' share a sentence frame ("I tend to ...", "Propensity to ...") or a format
#' (adjectives, fragments, third-person stems) look alike even when their
#' content differs, and texts from the same instrument look alike because they
#' share the instrument's style. Rewriting all texts in one form removes most
#' of these differences, so that similarity reflects content.
#'
#' @details
#' Each text is sent on its own, so the LLM cannot carry content from one
#' text to another.
#'
#' * `type = "item"`: the item is rewritten as a first-person statement
#'   ([item_template()]). The prompt asks to keep the same behaviour, thought
#'   or feeling, its situation, intensity and frequency, and the item's
#'   direction (negatively worded items stay negative); to drop only wording
#'   that carries no content (stems such as "I am someone who", "I see myself
#'   as someone who", hedges such as "I tend to"); and to keep wording that is
#'   content ("I like to", "I believe that", "rarely", "too much").
#' * `type = "definition"`: the definition is rewritten following
#'   [definition_template()], keeping its meaning and scope. The LLM sees the
#'   definition (and the optional `context`, e.g. the scale label), not the
#'   items: rewriting definitions from the items would turn them into item
#'   summaries and make a comparison of items and definitions (jingle-jangle
#'   analysis) circular.
#'
#' @param text Character vector of items or definitions. Names, if any, are
#'   kept.
#' @param type `"item"` or `"definition"`. Selects the default template and
#'   the rules of the prompt.
#' @param template Template text. Defaults to [item_template()] or
#'   [definition_template()].
#' @param context Optional character vector (same length as `text`) shown to
#'   the LLM to interpret each text, e.g. the scale labels of short
#'   definitions. For items, leave it `NULL`: a scale label would pull the item
#'   toward the scale's content.
#' @param provider,model,chat_args LLM settings, as in [llm_label_items()].
#' @param cache_dir Optional folder for caching each answer.
#' @param max_retries Number of attempts per text.
#' @param verbose Print progress.
#'
#' @return Character vector of harmonized texts, same length, order and names
#'   as `text`.
#'
#' @examples
#' \dontrun{
#' harmonize_text(
#'   c("Talkative", "Is outgoing, sociable.", "I tend to be lazy.",
#'     "Rarely get irritated."),
#'   type = "item", provider = "openai", model = "gpt-4.1-mini"
#' )
#' harmonize_text(
#'   c(aes = "Artistic interests and appreciation of beauty",
#'     imag = "Propensity to fantasize and daydream"),
#'   type = "definition",
#'   context = c("Aesthetic Sensitivity", "Imagination")
#' )
#' }
#' @export
harmonize_text <- function(
    text,
    type = c("item", "definition"),
    template = NULL,
    context = NULL,
    provider = c("openai", "anthropic", "google", "deepseek"),
    model = "gpt-4.1-mini",
    chat_args = list(),
    cache_dir = NULL,
    max_retries = 3,
    verbose = TRUE) {

  type <- match.arg(type)
  provider <- match.arg(provider)
  if (!is.null(context) && length(context) != length(text)) {
    stop("`context` must have the same length as `text`.", call. = FALSE)
  }
  if (is.null(template)) {
    template <- if (type == "item") item_template() else definition_template()
  }
  if (!requireNamespace("ellmer", quietly = TRUE)) {
    stop("Package `ellmer` is required. Install it with install.packages(\"ellmer\").",
         call. = FALSE)
  }
  schema <- do.call(ellmer::type_object, stats::setNames(
    list(ellmer::type_string(paste0("The harmonized ", type, "."))), type))

  out <- character(length(text))
  for (i in seq_along(text)) {
    ctx <- if (!is.null(context)) context[[i]]
    prompt <- if (type == "item") {
      embeddcv_item_prompt(text[[i]], template, ctx)
    } else {
      embeddcv_definition_prompt(text[[i]], template, ctx)
    }
    res <- embeddcv_llm_structured(prompt, schema, provider, model, chat_args,
                                   cache_dir, max_retries)
    out[i] <- as.character(res[[1]])
    if (verbose && (i %% 50 == 0 || i == length(text))) {
      message("Harmonized ", i, " of ", length(text), " ", type, "s.")
    }
  }
  names(out) <- names(text)
  out
}

#' @rdname harmonize_text
#' @param definitions,labels For `harmonize_definitions()`, a shortcut for
#'   `harmonize_text(type = "definition")`: the definitions and optional scale
#'   labels (passed as `context`).
#' @param ... Further arguments passed to `harmonize_text()`.
#' @export
harmonize_definitions <- function(definitions, template = definition_template(),
                                  labels = NULL, ...) {
  harmonize_text(definitions, type = "definition", template = template,
                 context = labels, ...)
}

embeddcv_item_prompt <- function(item, template, context = NULL) {
  paste0(
    "Below is an item from a self-report questionnaire of psychological ",
    "characteristics (personality, interests, values or attitudes). People ",
    "rate how well it describes them. Rewrite the item so that it follows the ",
    "template below. All items of the questionnaire will be rewritten in this ",
    "same form, so that they differ only in their psychological content, not ",
    "in their wording. If the item already follows the template, return it ",
    "unchanged or with only minimal changes.\n\n",
    "Template:\n", template, "\n\n",
    "Rules:\n",
    "- Keep the psychological meaning exactly: the same thought, feeling or ",
    "behaviour, the same situation, object or people, and the same intensity, ",
    "frequency and scope. Someone answering the rewritten item should give the ",
    "same answer as to the original.\n",
    "- Keep the direction of the item. A negatively worded item stays negative ",
    "('Rarely get irritated' -> 'I rarely get irritated.'); never turn an item ",
    "into its opposite.\n",
    "- Remove wording that carries no content: stems and hedges such as ",
    "'I am someone who', 'I see myself as someone who', 'I am the kind of ",
    "person who', 'I tend to', 'Tends to' ('Tends to be lazy' -> 'I am lazy.'; ",
    "'I tend to feel blue' -> 'I feel blue.'). The item already describes ",
    "how the person typically is.\n",
    "- Keep wording that is part of the content, such as preferences, beliefs, ",
    "abilities and qualifiers ('I like to', 'I believe that', 'I can', ",
    "'easily', 'rarely', 'too much', 'always').\n",
    "- Turn adjectives, fragments and third-person statements into a ",
    "first-person sentence ('Talkative' -> 'I am talkative.'; 'Is outgoing, ",
    "sociable' -> 'I am outgoing and sociable.'; 'Make friends easily' -> ",
    "'I make friends easily.').\n",
    "- Turn general statements and opinions into the person's own view ",
    "('Rules should be obeyed' -> 'I believe rules should be obeyed.').\n",
    "- Do not add examples, reasons or new content, and do not drop content: ",
    "if the item says two things, keep both.\n",
    "- Keep who does what to whom: if others cause the reaction in the ",
    "original, they cause it in the rewritten item ('People don't make me ",
    "lose my head easily' -> 'Other people do not easily make me lose my ",
    "head.').\n",
    "- Do not name the trait, the scale or the test.\n",
    "- Write in the language of the original item.\n\n",
    if (!is.null(context)) paste0("Context: ", context, "\n"),
    "Original item: ", item
  )
}

# Kept identical to the prompt of harmonize_definitions() in embeddcv <= 0.2,
# so cached answers stay valid.
embeddcv_definition_prompt <- function(definition, template, label = NULL) {
  paste0(
    "Rewrite the definition of a psychological scale so that it follows the ",
    "template below. If it already follows the template, return it with only ",
    "minimal changes.\n\n",
    "Template:\n", template, "\n\n",
    "Rules:\n",
    "- Keep the meaning and scope of the original definition: do not add ",
    "content, facets or behaviours that it does not imply, and do not drop ",
    "any of its content.\n",
    "- If the original names only one pole, infer the other pole from it.\n\n",
    if (!is.null(label)) paste0("Scale label: ", label, "\n"),
    "Original definition: ", definition
  )
}
