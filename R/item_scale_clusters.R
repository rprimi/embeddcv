# Item and scale clustering pipeline
#
# Phase A: item_clusters() -> label_clusters()
# Phase B: scale_clusters() -> plot_fallacies_by_k() -> scale_cluster_solution(),
#          plot_scale_tree()

#' Cluster items on a reduced embedding space (phase A)
#'
#' BERTopic-style clustering of items: the item embeddings are reduced to a
#' few dimensions with UMAP, and the items are clustered on those dimensions,
#' once for every number of clusters in `k`.
#'
#' @param item_emb Item embedding matrix or data frame (rows = items). Row
#'   names are used as item ids.
#' @param k Numbers of clusters to extract, e.g. `20:60`.
#' @param n_dims Number of UMAP dimensions (4 to 10 is the usual range).
#' @param method `"hclust"` (Ward clustering of the reduced space, cut at every
#'   `k`) or `"hdbscan"` (density clustering; needs the `dbscan` package, finds
#'   the number of clusters itself and ignores `k`; noise items are assigned to
#'   the nearest cluster).
#' @param min_size Minimum cluster size for `"hdbscan"`.
#' @param n_neighbors UMAP neighbourhood size.
#' @param seed Random seed for UMAP.
#'
#' @return Tibble with one row per item and solution: `item_id`, `k`,
#'   `cluster`. The UMAP coordinates are in `attr(x, "coords")`.
#'
#' @examples
#' \dontrun{
#' sol <- item_clusters(item_emb, k = 20:60)
#' dplyr::filter(sol, k == 40)
#' }
#' @export
item_clusters <- function(item_emb, k = 20:60, n_dims = 5,
                          method = c("hclust", "hdbscan"),
                          min_size = 5, n_neighbors = 15, seed = 42) {
  method <- match.arg(method)
  emb <- as.matrix(item_emb)
  ids <- rownames(emb) %||% as.character(seq_len(nrow(emb)))

  cfg <- umap::umap.defaults
  cfg$n_components <- n_dims
  cfg$n_neighbors <- n_neighbors
  cfg$metric <- "cosine"
  cfg$min_dist <- .01
  cfg$random_state <- seed
  coords <- umap::umap(emb, config = cfg)$layout
  dimnames(coords) <- list(ids, paste0("dim", seq_len(n_dims)))

  if (method == "hclust") {
    cuts <- stats::cutree(stats::hclust(stats::dist(coords), "ward.D2"), k = k)
    cuts <- matrix(cuts, nrow = length(ids), dimnames = list(NULL, k))
    out <- dplyr::as_tibble(cuts) |>
      dplyr::mutate(item_id = ids) |>
      tidyr::pivot_longer(-"item_id", names_to = "k", values_to = "cluster",
                          names_transform = as.integer) |>
      dplyr::arrange(.data$k)
  } else {
    if (!requireNamespace("dbscan", quietly = TRUE)) {
      stop("method = \"hdbscan\" needs the `dbscan` package.", call. = FALSE)
    }
    cl <- dbscan::hdbscan(coords, minPts = min_size)$cluster
    noise <- cl == 0
    if (any(noise) && any(!noise)) {
      centers <- rowsum(coords[!noise, , drop = FALSE], cl[!noise]) / as.vector(table(cl[!noise]))
      d <- as.matrix(stats::dist(rbind(centers, coords[noise, , drop = FALSE])))
      d <- d[-seq_len(nrow(centers)), seq_len(nrow(centers)), drop = FALSE]
      cl[noise] <- as.integer(rownames(centers))[apply(d, 1, which.min)]
    }
    out <- dplyr::tibble(item_id = ids, k = dplyr::n_distinct(cl), cluster = as.integer(cl))
  }
  attr(out, "coords") <- coords
  out
}

#' Label clusters of items with an LLM
#'
#' Sends the items of each cluster to an LLM (see [llm_label_items()]) and
#' returns a short label and a definition per cluster.
#'
#' @param item_text Character vector of item texts.
#' @param cluster Cluster of each item (same length as `item_text`).
#' @param item_emb Optional item embedding matrix, rows aligned with
#'   `item_text`. When given, clusters with more than `max_items` items are
#'   represented by the items closest to the cluster centroid; otherwise by
#'   their first `max_items` items.
#' @param max_items Maximum number of items sent to the LLM per cluster.
#' @param provider,model,chat_args,template,cache_dir Passed to
#'   [llm_label_items()].
#' @param verbose Print progress.
#'
#' @return Tibble with one row per cluster: `cluster`, `n_items`, `label`,
#'   `definition`.
#' @export
label_clusters <- function(item_text, cluster, item_emb = NULL, max_items = 40,
                           provider = "openai", model = "gpt-4.1-mini",
                           chat_args = list(), template = NULL, cache_dir = NULL,
                           verbose = TRUE) {
  stopifnot(length(item_text) == length(cluster))
  sets <- split(seq_along(cluster), cluster)
  res <- embeddcv_label_sets(sets, item_text, item_emb, max_items, provider, model,
                             chat_args, template, cache_dir, verbose)
  dplyr::tibble(cluster = unique(sort(cluster)), n_items = lengths(sets),
                label = res$label, definition = res$definition)
}

# Label a list of item sets (each a vector of row indices of `item_text`).
embeddcv_label_sets <- function(sets, item_text, item_emb, max_items, provider, model,
                                chat_args, template, cache_dir, verbose) {
  if (!is.null(item_emb)) item_emb <- as.matrix(item_emb)
  res <- purrr::imap(unname(sets), function(idx, i) {
    if (length(idx) > max_items) {
      if (is.null(item_emb)) {
        idx <- idx[seq_len(max_items)]
      } else {
        sim <- cosine_matrix(rbind(colMeans(item_emb[idx, , drop = FALSE]),
                                   item_emb[idx, , drop = FALSE]))[1, -1]
        idx <- idx[sort(order(sim, decreasing = TRUE)[seq_len(max_items)])]
      }
    }
    if (verbose && (i %% 10 == 0 || i == length(sets))) {
      message("Labeling cluster ", i, " of ", length(sets), ".")
    }
    llm_label_items(list(item_text[idx]), provider = provider, model = model,
                    chat_args = chat_args, template = template, cache_dir = cache_dir)
  })
  dplyr::bind_rows(res)
}

#' Count jingle and jangle fallacies over item pairs
#'
#' Scores every pair of items: content similarity is the item-item cosine,
#' label similarity is the cosine between the definitions of the two items'
#' clusters (1 when both items are in the same cluster). A pair is a
#' **jingle** when the items differ but their labels are alike, and a
#' **jangle** when the items are alike but their labels differ.
#'
#' @param item_cos Item-item cosine matrix.
#' @param cluster For each item (row of `item_cos`), the row of `label_cos`
#'   of its cluster (index or name).
#' @param label_cos Cosine matrix between the cluster definitions.
#' @param thresholds Named vector with `scale_low`, `scale_high` (item
#'   similarity cutoffs) and `label_low`, `label_high`, e.g. from
#'   [jingle_jangle_thresholds()].
#'
#' @return One-row tibble: `n_pairs`, `jingle`, `jangle`, `fallacy_sum`,
#'   `per_1000` (fallacies per 1,000 item pairs).
#' @export
count_item_fallacies <- function(item_cos, cluster, label_cos, thresholds) {
  ut <- upper.tri(item_cos)
  content <- item_cos[ut]
  label <- label_cos[cluster, cluster][ut]
  jingle <- sum(content < thresholds[["scale_low"]] & label > thresholds[["label_high"]])
  jangle <- sum(content > thresholds[["scale_high"]] & label < thresholds[["label_low"]])
  dplyr::tibble(n_pairs = length(content), jingle = jingle, jangle = jangle,
                fallacy_sum = jingle + jangle,
                per_1000 = 1000 * (jingle + jangle) / length(content))
}

#' Cluster scales, label the clusters and count item-level fallacies (phase B)
#'
#' For every number of clusters in `k`:
#'
#' 1. the scales are clustered on their content similarity (cosine between
#'    scale embeddings, the mean of the item embeddings of each scale);
#' 2. an LLM writes a label and a definition for each cluster from its items
#'    (a cluster with a single scale keeps that scale's label and definition);
#' 3. the new definitions are embedded;
#' 4. every item takes the cluster of its scale, and jingle and jangle
#'    fallacies are counted over all item pairs ([count_item_fallacies()]).
#'
#' The ruler is the same for every `k`: the cutoffs are the `probs` quantiles
#' of the item-item similarities and of the similarities between the input
#' scale definitions. The solution with `k` = number of scales is the input
#' taxonomy itself, scored on the same ruler.
#'
#' The clustering is hierarchical, so solutions are nested and a cluster that
#' appears at several `k` is labeled only once: the whole grid needs at most
#' (number of scales - 1) LLM calls.
#'
#' @param items Data frame with one row per item: `item_id`, `item_text`,
#'   `scale_id`. Other columns are kept.
#' @param item_emb Item embedding matrix; row names are `item_id`.
#' @param scales Data frame with one row per scale: `scale_id`, `label`,
#'   `definition` (e.g. the output of [label_clusters()], or the authors'
#'   scales and definitions).
#' @param embed_fun Function that takes a character vector and returns an
#'   embedding matrix, using the same model as `item_emb`.
#' @param k Numbers of clusters. Default: from 2 to the number of scales.
#' @param probs Quantiles for the low and high cutoffs.
#' @param hclust_method Agglomeration method for [stats::hclust()].
#' @param max_items,provider,model,chat_args,template,cache_dir Passed to the
#'   LLM labeling (see [label_clusters()]). `cache_dir` also caches the
#'   embeddings of the definitions.
#' @param verbose Print progress.
#'
#' @return A list of class `scale_clusters`:
#' \describe{
#'   \item{`fallacies`}{One row per `k`: `jingle`, `jangle`, `fallacy_sum`,
#'     `per_1000`.}
#'   \item{`solutions`}{`k`, `scale_id`, `cluster`.}
#'   \item{`clusters`}{`k`, `cluster`, `n_scales`, `n_items`, `label`,
#'     `definition`.}
#'   \item{`tree_nodes`}{One row per merge of the tree: `node`, `child_1`,
#'     `child_2` (negative = an input scale, positive = an earlier node),
#'     `n_scales`, `n_items`, semantic `alpha` and `beta`, the cosine of each
#'     part with the merged cluster (`cos_1`, `cos_2`), and the label and
#'     definition when the node was labeled.}
#'   \item{`thresholds`}{The cutoffs.}
#'   \item{`items`, `scales`, `tree`}{The inputs and the [stats::hclust()]
#'     tree of the scales.}
#' }
#' @export
scale_clusters <- function(items, item_emb, scales, embed_fun, k = NULL,
                           probs = c(.25, .75), hclust_method = "ward.D2",
                           max_items = 40, provider = "openai", model = "gpt-4.1-mini",
                           chat_args = list(), template = NULL, cache_dir = NULL,
                           verbose = TRUE) {
  stopifnot(all(c("item_id", "item_text", "scale_id") %in% names(items)),
            all(c("scale_id", "label", "definition") %in% names(scales)),
            setequal(items$scale_id, scales$scale_id))
  items <- dplyr::as_tibble(items) |> dplyr::mutate(scale_id = as.character(.data$scale_id))
  scales <- dplyr::as_tibble(scales) |> dplyr::mutate(scale_id = as.character(.data$scale_id))
  n <- nrow(scales)
  k <- sort(k %||% 2:n)
  stopifnot(min(k) >= 2, max(k) <= n)
  item_emb <- as.matrix(item_emb)[as.character(items$item_id), , drop = FALSE]

  # content side: items and scales
  item_cos <- cosine_matrix(item_emb)
  scale_emb <- get_scale_embeddings(item_emb, items$scale_id)[scales$scale_id, , drop = FALSE]
  scale_cos <- cosine_matrix(scale_emb)

  # label side: the input definitions, and the fixed ruler
  def_emb <- embeddcv_cached_embed(scales$definition, embed_fun, cache_dir)
  rownames(def_emb) <- scales$scale_id
  thresholds <- jingle_jangle_thresholds(item_cos, cosine_matrix(def_emb), probs = probs)

  # nested solutions: scale -> cluster for every k
  tree <- stats::hclust(stats::as.dist(1 - scale_cos), method = hclust_method)
  cuts <- matrix(stats::cutree(tree, k = k), nrow = n, dimnames = list(NULL, k))
  solutions <- dplyr::as_tibble(cuts) |>
    dplyr::mutate(scale_id = scales$scale_id) |>
    tidyr::pivot_longer(-"scale_id", names_to = "k", values_to = "cluster",
                        names_transform = as.integer) |>
    dplyr::arrange(.data$k, .data$cluster)

  # every distinct cluster (a set of scales), labeled once
  clusters <- solutions |>
    dplyr::group_by(.data$k, .data$cluster) |>
    dplyr::summarise(n_scales = dplyr::n(),
                     key = paste(sort(.data$scale_id), collapse = "|"),
                     scale_ids = list(.data$scale_id), .groups = "drop")
  nodes <- dplyr::distinct(clusters, .data$key, .keep_all = TRUE) |>
    dplyr::select("key", "n_scales", "scale_ids")
  single <- nodes$n_scales == 1
  nodes$label <- nodes$definition <- NA_character_
  own <- match(unlist(nodes$scale_ids[single]), scales$scale_id)
  nodes$label[single] <- scales$label[own]
  nodes$definition[single] <- scales$definition[own]

  if (any(!single)) {
    if (verbose) message(sum(!single), " distinct clusters to label.")
    sets <- lapply(nodes$scale_ids[!single], function(s) which(items$scale_id %in% s))
    res <- embeddcv_label_sets(sets, items$item_text, item_emb, max_items, provider, model,
                               chat_args, template, cache_dir, verbose)
    nodes$label[!single] <- res$label
    nodes$definition[!single] <- res$definition
  }
  node_emb <- matrix(NA_real_, nrow(nodes), ncol(def_emb), dimnames = list(nodes$key, NULL))
  node_emb[single, ] <- def_emb[own, , drop = FALSE]
  if (any(!single)) {
    node_emb[!single, ] <- embeddcv_cached_embed(nodes$definition[!single], embed_fun, cache_dir)
  }

  clusters <- clusters |>
    dplyr::left_join(dplyr::select(nodes, "key", "label", "definition"), by = "key") |>
    dplyr::mutate(n_items = purrr::map_int(.data$scale_ids, ~ sum(items$scale_id %in% .x)))

  # every merge of the tree: its parts, semantic alpha and beta, and labels
  item_scale <- match(items$scale_id, scales$scale_id)
  tree_nodes <- embeddcv_tree_nodes(tree, item_scale, item_emb, item_cos, scales$scale_id) |>
    dplyr::left_join(dplyr::select(nodes, "key", "label", "definition"), by = "key")

  # item-level fallacies at every k
  fallacies <- purrr::map_dfr(k, function(kk) {
    cl <- clusters[clusters$k == kk, ]
    label_cos <- cosine_matrix(node_emb[cl$key, , drop = FALSE])
    item_cl <- match(cuts[item_scale, as.character(kk)], cl$cluster)
    dplyr::bind_cols(k = kk, count_item_fallacies(item_cos, item_cl, label_cos, thresholds))
  })

  structure(
    list(fallacies = fallacies,
         solutions = solutions,
         clusters = dplyr::select(clusters, "k", "cluster", "n_scales", "n_items",
                                  "label", "definition"),
         tree_nodes = dplyr::select(tree_nodes, -"key"),
         thresholds = thresholds, items = items, scales = scales, tree = tree),
    class = c("scale_clusters", "list")
  )
}

#' Plot item-level fallacies across the number of clusters
#'
#' @param x Output of [scale_clusters()].
#' @param per_1000 Plot fallacies per 1,000 item pairs instead of counts.
#'
#' @return A ggplot: jingle, jangle and total fallacies by `k`. The dashed
#'   line is the input taxonomy (each scale on its own), when `k` = number of
#'   scales was scored; the dotted line marks the `k` with fewest fallacies.
#' @export
plot_fallacies_by_k <- function(x, per_1000 = FALSE) {
  f <- x$fallacies
  scale <- if (per_1000) 1000 / f$n_pairs[1] else 1
  n <- nrow(x$scales)
  input <- f$fallacy_sum[f$k == n] * scale
  f <- f[f$k < n, ]
  best <- f$k[which.min(f$fallacy_sum)]
  long <- f |>
    tidyr::pivot_longer(c("fallacy_sum", "jingle", "jangle"), names_to = "type") |>
    dplyr::mutate(value = .data$value * scale,
                  type = factor(.data$type, c("fallacy_sum", "jingle", "jangle"),
                                c("Jingle + jangle", "Jingle", "Jangle")))

  ggplot2::ggplot(long, ggplot2::aes(.data$k, .data$value, colour = .data$type)) +
    ggplot2::geom_hline(yintercept = input, linetype = 2, colour = "grey45") +
    ggplot2::geom_vline(xintercept = best, linetype = 3, colour = "grey40") +
    ggplot2::geom_line(linewidth = .6) +
    ggplot2::geom_point(size = 1.3) +
    ggplot2::scale_colour_manual(
      values = c("Jingle + jangle" = "grey15", Jingle = "#2C7FB8", Jangle = "#B23A7A"),
      name = NULL) +
    ggplot2::labs(
      x = "Number of clusters (k)",
      y = if (per_1000) "Fallacies per 1,000 item pairs" else "Fallacious item pairs",
      caption = paste0("Dotted: fewest fallacies (k = ", best, ")",
                       if (length(input)) paste0("; dashed: input scales (", n, ")"))) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(legend.position = "bottom")
}

#' Extract one solution of the scale clustering, with its figures
#'
#' @param x Output of [scale_clusters()].
#' @param k Number of clusters of the solution to extract.
#' @param by Name of a column of `items` to compare the clusters with in the
#'   figures, e.g. the authors' original scales. Default: the input scales.
#' @param n_alluvial Number of `by` groups shown in the alluvial plot (those
#'   spread over most clusters).
#'
#' @return A list:
#' \describe{
#'   \item{`clusters`}{One row per cluster, in dendrogram order: `cluster`,
#'     `label`, `definition`, `n_scales`, `n_items`, `scales` (the input
#'     scales it contains).}
#'   \item{`items`}{The items with `scale_label`, `cluster`, `cluster_label`.}
#'   \item{`fallacies`}{Item-level fallacies of this solution.}
#'   \item{`plot_circle`}{The input scales around a circle, linked to their
#'     cluster inside it. Clusters that merge two or more scales are coloured
#'     and labelled; scales left on their own are grey.}
#'   \item{`plot_iclust`}{ICLUST-style diagram (as in `psych::ICLUST`) of the
#'     merges below this solution: input scales are boxes, merged clusters are
#'     ellipses with their label, semantic alpha (\eqn{k\bar{c}/(1+(k-1)\bar{c})},
#'     \eqn{\bar{c}} = mean item-item cosine), beta (split-half between the two
#'     merged parts) and number of items; arrows carry the cosine between each
#'     part and the merged cluster. Scales left on their own are not shown.}
#'   \item{`plot_heatmap`}{Contingency of `by` x clusters (number of items).}
#'   \item{`plot_alluvial`}{Where the items of the most-split `by` groups end
#'     up (needs the `ggalluvial` package, else `NULL`).}
#' }
#' @export
scale_cluster_solution <- function(x, k, by = "scale_id", n_alluvial = 12) {
  kk <- k
  stopifnot(kk %in% x$fallacies$k, by %in% names(x$items))
  sol <- x$solutions[x$solutions$k == kk, c("scale_id", "cluster")]

  # renumber the clusters in dendrogram order, so neighbours are similar
  pos <- match(sol$scale_id, x$scales$scale_id[x$tree$order])
  sol$cluster_new <- dplyr::dense_rank(stats::ave(pos, sol$cluster, FUN = min))
  sol <- dplyr::left_join(sol, dplyr::select(x$scales, "scale_id", scale_label = "label"),
                          by = "scale_id")

  clusters <- x$clusters[x$clusters$k == kk, ] |>
    dplyr::left_join(
      sol |> dplyr::group_by(.data$cluster, .data$cluster_new) |>
        dplyr::summarise(scales = paste(.data$scale_label, collapse = "; "), .groups = "drop"),
      by = "cluster") |>
    dplyr::transmute(cluster = .data$cluster_new, .data$label, .data$definition,
                     .data$n_scales, .data$n_items, .data$scales) |>
    dplyr::arrange(.data$cluster) |>
    dplyr::mutate(label = make.unique(.data$label, sep = " "))

  items <- x$items |>
    dplyr::left_join(dplyr::transmute(sol, .data$scale_id, .data$scale_label,
                                      cluster = .data$cluster_new), by = "scale_id") |>
    dplyr::left_join(dplyr::select(clusters, "cluster", cluster_label = "label"), by = "cluster")

  # heatmap: `by` groups (rows, ordered by their main cluster) x clusters
  ct <- dplyr::count(items, group = .data[[by]], .data$cluster, .data$cluster_label)
  if (by == "scale_id") ct$group <- x$scales$label[match(ct$group, x$scales$scale_id)]
  row_ord <- ct |> dplyr::group_by(.data$group) |>
    dplyr::summarise(pos = .data$cluster[which.max(.data$n)], .groups = "drop") |>
    dplyr::arrange(.data$pos)
  plot_heatmap <- ct |>
    dplyr::mutate(group = factor(.data$group, rev(row_ord$group)),
                  cluster_label = factor(.data$cluster_label, clusters$label)) |>
    ggplot2::ggplot(ggplot2::aes(.data$cluster_label, .data$group, fill = .data$n)) +
    ggplot2::geom_tile() +
    ggplot2::scale_fill_viridis_c(option = "magma", direction = -1, trans = "sqrt",
                                  name = "Items") +
    ggplot2::labs(x = paste0("Cluster (k = ", kk, ")"), y = NULL) +
    ggplot2::theme_minimal(base_size = 9) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 60, hjust = 1),
                   panel.grid = ggplot2::element_blank(),
                   panel.background = ggplot2::element_rect(fill = "grey97", colour = NA))

  # alluvial: the `by` groups spread over most clusters
  plot_alluvial <- NULL
  if (requireNamespace("ggalluvial", quietly = TRUE)) {
    top <- ct |> dplyr::count(.data$group, name = "n_clusters") |>
      dplyr::slice_max(.data$n_clusters, n = n_alluvial, with_ties = FALSE)
    plot_alluvial <- ct |>
      dplyr::filter(.data$group %in% top$group) |>
      ggplot2::ggplot(ggplot2::aes(axis1 = .data$group, axis2 = .data$cluster_label,
                                   y = .data$n)) +
      ggalluvial::geom_alluvium(ggplot2::aes(fill = .data$group), alpha = .75, width = 1 / 6) +
      ggalluvial::geom_stratum(width = 1 / 6, fill = "grey95", colour = "grey60") +
      ggplot2::geom_text(stat = ggalluvial::StatStratum,
                         ggplot2::aes(label = ggplot2::after_stat(stratum)), size = 2.6) +
      ggplot2::scale_x_discrete(limits = c(by, "Cluster"), expand = c(.12, .05)) +
      ggplot2::scale_fill_viridis_d(option = "turbo", guide = "none") +
      ggplot2::labs(y = "Items") +
      ggplot2::theme_minimal(base_size = 11)
  }

  list(clusters = clusters, items = items,
       fallacies = x$fallacies[x$fallacies$k == kk, ],
       plot_circle = embeddcv_plot_circle(sol, clusters, kk),
       plot_iclust = embeddcv_plot_iclust(x, kk),
       plot_heatmap = plot_heatmap, plot_alluvial = plot_alluvial)
}

# Circle plot of one solution, in the style of Wulff & Mata (2025, Fig. 4C):
# input scales on the rim (dendrogram order), each linked to its cluster node
# inside; node and label size grow with the number of scales. Scales left on
# their own are grey and have no node.
embeddcv_plot_circle <- function(sol, clusters, k) {
  n <- nrow(sol)
  sol$theta <- 2 * pi * (rank(sol$cluster_new * 1e6 + seq_len(n)) - .5) / n
  cl <- sol |>
    dplyr::group_by(cluster = .data$cluster_new) |>
    dplyr::summarise(theta = mean(.data$theta), n_scales = dplyr::n()) |>
    dplyr::left_join(dplyr::select(clusters, "cluster", "label"), by = "cluster") |>
    dplyr::filter(.data$n_scales > 1)
  cl$col <- embeddcv_relabel_palette(nrow(cl), "magma", begin = .1, end = .85)
  sol$col <- dplyr::coalesce(cl$col[match(sol$cluster_new, cl$cluster)], "grey60")

  # text angle that keeps labels readable on the left half of the circle
  flip <- function(theta) theta > pi / 2 & theta < 3 * pi / 2
  angle <- function(theta) ifelse(flip(theta), theta * 180 / pi + 180, theta * 180 / pi)
  r_in <- .45
  links <- dplyr::inner_join(sol, dplyr::select(cl, cluster_new = "cluster", theta_cl = "theta"),
                             by = "cluster_new")

  ggplot2::ggplot() +
    ggplot2::geom_segment(
      data = links,
      ggplot2::aes(x = cos(.data$theta), y = sin(.data$theta),
                   xend = r_in * cos(.data$theta_cl), yend = r_in * sin(.data$theta_cl),
                   colour = mix_col(.data$col, "white", .55)), linewidth = .4) +
    ggplot2::geom_point(
      data = sol, ggplot2::aes(cos(.data$theta), sin(.data$theta), colour = .data$col),
      size = .9) +
    ggplot2::geom_point(
      data = cl, ggplot2::aes(r_in * cos(.data$theta), r_in * sin(.data$theta),
                              colour = .data$col, size = 1.5 + sqrt(.data$n_scales))) +
    ggplot2::geom_text(
      data = sol,
      ggplot2::aes(1.03 * cos(.data$theta), 1.03 * sin(.data$theta), label = .data$scale_label,
                   angle = angle(.data$theta), hjust = ifelse(flip(.data$theta), 1, 0),
                   colour = .data$col), size = 2.1) +
    ggplot2::geom_text(
      data = cl,
      ggplot2::aes((r_in + .05) * cos(.data$theta), (r_in + .05) * sin(.data$theta),
                   label = stringr::str_wrap(.data$label, 18), angle = angle(.data$theta),
                   hjust = ifelse(flip(.data$theta), 1, 0),
                   size = pmin(5.5, 2.6 * .data$n_scales^.3)),
      colour = "grey10", lineheight = .8) +
    ggplot2::scale_colour_identity() +
    ggplot2::scale_size_identity() +
    ggplot2::coord_equal(xlim = c(-1.55, 1.55), ylim = c(-1.55, 1.55)) +
    ggplot2::labs(title = paste0(n, " scales in ", k, " clusters (",
                                 nrow(cl), " merge two or more scales)")) +
    ggplot2::theme_void() +
    ggplot2::theme(plot.title = ggplot2::element_text(hjust = .5))
}

# One row per merge of the scale tree, with the semantic alpha and beta of the
# merged cluster and the cosine of each part with it.
embeddcv_tree_nodes <- function(tree, item_scale, item_emb, item_cos, scale_ids) {
  item_idx <- split(seq_along(item_scale), item_scale)
  cosine <- function(a, b) sum(a * b) / sqrt(sum(a^2) * sum(b^2))
  members <- vector("list", nrow(tree$merge))
  rows <- vector("list", nrow(tree$merge))
  for (i in seq_len(nrow(tree$merge))) {
    parts <- lapply(tree$merge[i, ], function(j) if (j < 0) -j else members[[j]])
    members[[i]] <- unlist(parts)
    it <- lapply(parts, function(p) unlist(item_idx[as.character(p)], use.names = FALSE))
    all <- unlist(it)
    m <- length(all)
    total <- sum(item_cos[all, all])
    cbar <- (total - m) / (m * (m - 1))
    centre <- colMeans(item_emb[all, , drop = FALSE])
    part_cos <- vapply(it, function(p) cosine(colMeans(item_emb[p, , drop = FALSE]), centre), 0)
    rows[[i]] <- dplyr::tibble(
      node = i, child_1 = tree$merge[i, 1], child_2 = tree$merge[i, 2],
      key = paste(sort(scale_ids[members[[i]]]), collapse = "|"),
      n_scales = length(members[[i]]), n_items = m,
      alpha = m * cbar / (1 + (m - 1) * cbar),
      beta = 4 * sum(item_cos[it[[1]], it[[2]]]) / total,
      cos_1 = part_cos[1], cos_2 = part_cos[2])
  }
  dplyr::bind_rows(rows)
}

# ICLUST-style diagram of the merges below the solution with k clusters.
embeddcv_plot_iclust <- function(x, k, wrap = 20, label_space = 2.5) {
  n <- nrow(x$scales)
  tn <- x$tree_nodes[seq_len(n - k), ]
  if (nrow(tn) == 0) return(NULL)
  id <- function(j) ifelse(j < 0, paste0("s", -j), paste0("n", j))
  tn$id <- id(tn$node)
  tn$c1 <- id(tn$child_1)
  tn$c2 <- id(tn$child_2)

  # layout: scales in dendrogram order (y); a node sits between its parts,
  # one level to the right of the deeper one
  leaf_idx <- -c(tn$child_1, tn$child_2)
  leaf_idx <- x$tree$order[x$tree$order %in% leaf_idx[leaf_idx > 0]]
  leaves <- paste0("s", leaf_idx)
  y <- stats::setNames(-seq_along(leaves), leaves)
  px <- stats::setNames(rep(0, length(leaves)), leaves)
  for (i in seq_len(nrow(tn))) {
    y[tn$id[i]] <- mean(y[c(tn$c1[i], tn$c2[i])])
    px[tn$id[i]] <- 1 + max(px[c(tn$c1[i], tn$c2[i])])
  }
  # colour by final cluster (the root each node belongs to)
  root <- stats::setNames(names(y), names(y))
  for (i in rev(seq_len(nrow(tn)))) root[c(tn$c1[i], tn$c2[i])] <- root[tn$id[i]]
  roots <- unique(root[order(-y[root])])
  col_of <- stats::setNames(
    embeddcv_relabel_palette(length(roots), "magma", begin = .1, end = .85), roots)[root]
  names(col_of) <- names(root)

  fmt <- function(v) sub("^0", "", sprintf("%.2f", v))
  ell <- data.frame(
    id = tn$id, x = px[tn$id], y = y[tn$id], col = col_of[tn$id],
    label = paste0(
      ifelse(is.na(tn$label), "", paste0(stringr::str_wrap(tn$label, wrap), "\n")),
      "\u03b1=", fmt(tn$alpha), " \u03b2=", fmt(tn$beta), " N=", tn$n_items))
  a <- .46
  b <- .95
  t <- seq(0, 2 * pi, length.out = 60)
  ell_poly <- do.call(rbind, lapply(seq_len(nrow(ell)), function(i) {
    data.frame(id = ell$id[i], x = ell$x[i] + a * cos(t), y = ell$y[i] + b * sin(t),
               col = ell$col[i])
  }))

  # arrows from each cluster to its two parts, ending at the box or ellipse border
  border <- function(id, tx, ty) {
    if (id %in% leaves) return(c(0, y[[id]]))
    ang <- atan2((ty - y[[id]]) / b, (tx - px[[id]]) / a)
    c(px[[id]] + a * cos(ang), y[[id]] + b * sin(ang))
  }
  edges <- do.call(rbind, lapply(seq_len(nrow(tn)), function(i) {
    do.call(rbind, lapply(1:2, function(j) {
      ch <- c(tn$c1[i], tn$c2[i])[j]
      from <- border(tn$id[i], px[[ch]], y[[ch]])
      to <- border(ch, px[[tn$id[i]]], y[[tn$id[i]]])
      data.frame(x = from[1], y = from[2], xend = to[1], yend = to[2],
                 cos = c(tn$cos_1[i], tn$cos_2[i])[j], col = col_of[[tn$id[i]]])
    }))
  }))
  boxes <- data.frame(x = -.05, y = y[leaves], col = col_of[leaves],
                      label = x$scales$label[leaf_idx])

  ggplot2::ggplot() +
    ggplot2::geom_segment(
      data = edges,
      ggplot2::aes(x = .data$x, y = .data$y, xend = .data$xend, yend = .data$yend,
                   colour = .data$col),
      linewidth = .35, arrow = grid::arrow(length = grid::unit(.06, "in"), type = "closed")) +
    ggplot2::geom_text(
      data = edges,
      ggplot2::aes(x = (.data$x + .data$xend) / 2, y = (.data$y + .data$yend) / 2,
                   label = fmt(.data$cos)),
      size = 1.8, colour = "grey30", vjust = -.3) +
    ggplot2::geom_polygon(
      data = ell_poly,
      ggplot2::aes(x = .data$x, y = .data$y, group = .data$id, colour = .data$col),
      fill = "white", linewidth = .4) +
    ggplot2::geom_text(
      data = ell, ggplot2::aes(x = .data$x, y = .data$y, label = .data$label),
      size = 1.9, lineheight = .85) +
    ggplot2::geom_label(
      data = boxes,
      ggplot2::aes(x = .data$x, y = .data$y, label = .data$label, colour = .data$col),
      hjust = 1, size = 2.2, label.r = grid::unit(0, "pt"),
      label.padding = grid::unit(1.5, "pt")) +
    ggplot2::scale_colour_identity() +
    ggplot2::xlim(-label_space, max(px) + .6) +
    ggplot2::labs(title = paste0("Merges below the solution with ", k, " clusters")) +
    ggplot2::theme_void() +
    ggplot2::theme(plot.title = ggplot2::element_text(hjust = .5))
}

#' Interactive tree of the scale clustering
#'
#' Dendrogram (plotly) of the hierarchical clustering of the scales. The input
#' scales are on the left (y axis); each merge is a node at the number of
#' clusters `k` where it first appears, and moving right `k` decreases. Nodes
#' are coloured by the cluster they belong to at `colour_k`; merges that only
#' appear below it are grey. Hovering
#' a scale shows its label, definition and items; hovering a merge shows its
#' label and definition, the range of `k` where it exists, its number of
#' items and its semantic alpha and beta.
#'
#' @param x Output of [scale_clusters()].
#' @param k Smallest number of clusters shown: merges below it are left out.
#'   Default: the smallest `k` scored.
#' @param mark_k Optional values of `k` marked with a dotted vertical line,
#'   e.g. the solutions you chose.
#' @param colour_k Solution whose clusters give the colours. Default: the
#'   smallest `mark_k`, or `k` when no `mark_k` is given.
#' @param show_text Print the label of each merge next to its node (hover
#'   always shows it).
#' @param wrap Width used to wrap definitions and items in the hover box.
#' @param max_items Maximum number of items listed in the hover of a scale.
#' @param height Plot height in pixels. Defaults to 16 px per scale.
#'
#' @return A plotly object.
#' @export
plot_scale_tree <- function(x, k = min(x$fallacies$k), mark_k = NULL,
                            colour_k = if (length(mark_k)) min(mark_k) else k,
                            show_text = TRUE, wrap = 60, max_items = 15, height = NULL) {
  n <- nrow(x$scales)
  tn <- x$tree_nodes[seq_len(n - k), ]
  tn$x <- n - tn$node                                  # k where the merge appears
  br <- function(s) gsub("\n", "<br>", stringr::str_wrap(s, wrap))
  fmt <- function(v) sub("^0", "", sprintf("%.2f", v))

  # y: scales in dendrogram order; a merge sits at the mean of its parts
  leaf_y <- stats::setNames(seq_len(n), x$tree$order)
  y_of <- function(j) if (j < 0) leaf_y[[as.character(-j)]] else tn$y[j]
  x_of <- function(j) if (j < 0) n else tn$x[j]
  tn$y <- NA_real_
  for (i in seq_len(nrow(tn))) tn$y[i] <- mean(c(y_of(tn$child_1[i]), y_of(tn$child_2[i])))

  # colour: the cluster each node belongs to at `colour_k`; merges that
  # appear only below it are grey
  n_col <- min(nrow(tn), n - colour_k)
  root <- c(stats::setNames(-seq_len(n), paste0("s", seq_len(n))),
            stats::setNames(seq_len(nrow(tn)), paste0("n", seq_len(nrow(tn)))))
  key <- function(j) ifelse(j < 0, paste0("s", -j), paste0("n", j))
  for (i in rev(seq_len(n_col))) root[key(c(tn$child_1[i], tn$child_2[i]))] <- root[key(i)]
  root[root > n_col] <- 0L
  merged_roots <- unique(root[root > 0])
  merged_roots <- merged_roots[order(tn$y[merged_roots])]
  pal <- stats::setNames(
    embeddcv_relabel_palette(length(merged_roots), "magma", begin = .1, end = .85),
    merged_roots)
  col_of <- function(j) {
    r <- root[key(j)]
    ifelse(r > 0, pal[as.character(r)], "#8F9AA3")
  }

  # segments: each part runs from its own k to the k of its merge, then a
  # vertical line joins the two parts; clusters left at the end run to `k`
  parent <- integer(n + nrow(tn))
  names(parent) <- c(paste0("s", seq_len(n)), paste0("n", seq_len(nrow(tn))))
  for (i in seq_len(nrow(tn))) parent[key(c(tn$child_1[i], tn$child_2[i]))] <- i
  ends <- lapply(names(parent), function(nm) {
    j <- if (startsWith(nm, "s")) -as.integer(substring(nm, 2)) else as.integer(substring(nm, 2))
    data.frame(x = x_of(j), xend = if (parent[[nm]] > 0) tn$x[parent[[nm]]] else k,
               y = y_of(j), yend = y_of(j))
  })
  joins <- lapply(seq_len(nrow(tn)), function(i) {
    data.frame(x = tn$x[i], xend = tn$x[i],
               y = y_of(tn$child_1[i]), yend = y_of(tn$child_2[i]))
  })
  segs <- do.call(rbind, c(ends, joins))

  # hover of the scales: label, definition, items
  items_of <- split(x$items$item_text, x$items$scale_id)
  leaves <- data.frame(
    x = n, y = leaf_y[as.character(seq_len(n))], col = col_of(-seq_len(n)),
    hover = vapply(seq_len(n), function(j) {
      it <- items_of[[x$scales$scale_id[j]]]
      more <- length(it) - max_items
      it <- gsub("\n", "<br>&nbsp;&nbsp;", stringr::str_wrap(utils::head(it, max_items), wrap - 2))
      paste0("<b>", x$scales$label[j], "</b><br>scale ", x$scales$scale_id[j], " | ",
             length(items_of[[x$scales$scale_id[j]]]), " items<br><br>",
             br(x$scales$definition[j]), "<br><br><i>Items:</i><br>",
             paste0("\u2022 ", it, collapse = "<br>"),
             if (more > 0) paste0("<br>... and ", more, " more"))
    }, character(1))
  )

  # hover of the merges: label, k range, size, alpha, beta, definition
  # range of k where each merge exists, from the full tree
  full <- x$tree_nodes
  full_parent <- integer(nrow(full))
  for (i in seq_len(nrow(full))) {
    ch <- c(full$child_1[i], full$child_2[i])
    full_parent[ch[ch > 0]] <- i
  }
  k_low <- ifelse(full_parent[seq_len(nrow(tn))] > 0,
                  n - full_parent[seq_len(nrow(tn))] + 1, 1)
  nodes <- data.frame(
    x = tn$x, y = tn$y, col = col_of(seq_len(nrow(tn))),
    text = if (show_text) dplyr::coalesce(tn$label, "") else "",
    hover = paste0(
      "<b>", dplyr::coalesce(tn$label, "(not labeled)"), "</b><br>",
      "k = ", tn$x, ifelse(k_low < tn$x, paste0(" to ", k_low), ""), " | ",
      tn$n_scales, " scales | ", tn$n_items, " items<br>",
      "\u03b1 = ", fmt(tn$alpha), " | \u03b2 = ", fmt(tn$beta), "<br><br>",
      br(dplyr::coalesce(tn$definition, "")))
  )

  p <- plotly::plot_ly(height = height %||% (16 * n + 150))
  p <- plotly::add_segments(p, data = segs, x = ~x, xend = ~xend, y = ~y, yend = ~yend,
                            line = list(color = "#B8C0C6", width = 1),
                            hoverinfo = "none", showlegend = FALSE)
  p <- plotly::add_trace(p, data = leaves, x = ~x, y = ~y, type = "scatter", mode = "markers",
                         hovertext = ~hover, hoverinfo = "text", showlegend = FALSE,
                         marker = list(color = ~col, size = 6))
  if (nrow(nodes) > 0) {
    p <- plotly::add_trace(p, data = nodes, x = ~x, y = ~y, type = "scatter",
                           mode = "markers+text", text = ~text, textposition = "top left",
                           textfont = list(size = 9, color = mix_col(nodes$col, "black", .35)),
                           hovertext = ~hover, hoverinfo = "text", showlegend = FALSE,
                           marker = list(color = ~col, size = 8))
  }
  lines <- lapply(mark_k, function(m) {
    list(type = "line", x0 = m, x1 = m, y0 = 0, y1 = n + 1,
         line = list(dash = "dot", color = "grey40", width = 1))
  })
  plotly::layout(
    p,
    shapes = lines,
    xaxis = list(title = "Number of clusters (k)", autorange = "reversed", zeroline = FALSE,
                 range = c(n + 1, k - 1)),
    yaxis = list(title = "", tickvals = seq_len(n),
                 ticktext = x$scales$label[as.integer(names(leaf_y))],
                 tickfont = list(size = 9), automargin = TRUE, zeroline = FALSE,
                 showgrid = FALSE),
    hoverlabel = list(align = "left")
  )
}

