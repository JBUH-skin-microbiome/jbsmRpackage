# Functions are kept as in the original scripts.
#   [jbsm fix]    = error / bug fix (approved)
#   [jbsm change] = change requested by the lab (duplicate merge, new option)
# Source of each function is noted in its roxygen header.

# Source: CA_HV_reseq_R Script/Microbiome_Analysis_Functions.R
#' Alpha diversity table merged with sample metadata
#'
#' Original: CA_HV_reseq_R Microbiome_Analysis_Functions.R
#' @param physeq_obj See original script.
#' @param indices See original script.
#' @param sample_id_col See original script.
#' @export
create_alpha_diversity_df <- function(physeq_obj,
                                      indices = c("Observed", "Chao1", "Shannon", "Simpson", "InvSimpson"),
                                      sample_id_col = "SampleID") {
  richness_indices <- setdiff(indices, "FaithPD")
  
  alpha_df <- if (length(richness_indices) > 0) {
    phyloseq::estimate_richness(physeq_obj, measures = richness_indices)
  } else {
    data.frame(row.names = phyloseq::sample_names(physeq_obj))
  }
  
  # [jbsm fix] estimate_richness() renames samples (digit start / "-"), so indexing by sample_names gave all-NA rows
  rownames(alpha_df) <- phyloseq::sample_names(physeq_obj)
  alpha_df <- alpha_df[phyloseq::sample_names(physeq_obj), , drop = FALSE]
  
  if ("FaithPD" %in% indices) {
    otu <- as(phyloseq::otu_table(physeq_obj), "matrix")
    
    if (phyloseq::taxa_are_rows(physeq_obj)) {
      otu <- t(otu)
    }
    
    tree <- phyloseq::phy_tree(physeq_obj)
    
    taxa_keep <- intersect(colnames(otu), tree$tip.label)
    
    otu <- otu[, taxa_keep, drop = FALSE]
    tree <- ape::keep.tip(tree, taxa_keep)
    
    alpha_df$FaithPD <- picante::pd(samp = otu,
                                    tree = tree,
                                    include.root = FALSE)$PD
  }
  
  alpha_df <- alpha_df[, indices, drop = FALSE]
  
  metadata_df <- as.data.frame(phyloseq::sample_data(physeq_obj))
  
  alpha_df[[sample_id_col]] <- rownames(alpha_df)
  metadata_df[[sample_id_col]] <- rownames(metadata_df)
  
  alpha_df <- alpha_df[, c(sample_id_col, indices), drop = FALSE]
  
  metadata_df <- metadata_df[rownames(alpha_df), setdiff(names(metadata_df), sample_id_col), drop = FALSE]
  
  cbind(alpha_df, metadata_df)
}

# Source: CA_HV_reseq_R Script/Microbiome_Analysis_Functions.R
#' Alpha diversity mean/CI, Kruskal-Wallis and pairwise Wilcoxon
#'
#' Original: CA_HV_reseq_R Microbiome_Analysis_Functions.R
#' @param df See original script.
#' @param group See original script.
#' @param indices See original script.
#' @param p_adjust_method See original script.
#' @param exact See original script.
#' @export
alpha_df <- function(df,
                     group,
                     indices = c("Observed",
                                 "Chao1",
                                 "FaithPD",
                                 "InvSimpson",
                                 "Simpson",
                                 "Shannon"),
                     p_adjust_method = "BH",
                     exact = NULL) {
  indices <- intersect(indices, names(df))
  
  group_vec <- df[[group]]
  
  compar <- if (is.factor(group_vec)) {
    levels(droplevels(group_vec))
  } else {
    unique(as.character(group_vec[!is.na(group_vec)]))
  }
  
  compar <- compar[!is.na(compar)]
  
  safe_wilcox <- function(x, y) {
    if (length(x) == 0 || length(y) == 0) {
      return(NA_real_)
    }
    
    tryCatch(
      suppressWarnings(stats::wilcox.test(x, y, exact = exact)$p.value),
      error = function(e)
        NA_real_
    )
  }
  
  safe_kruskal <- function(dat) {
    if (length(unique(dat$.group)) < 3) {
      return(NA_real_)
    }
    
    tryCatch(
      stats::kruskal.test(.value ~ .group, data = dat)$p.value,
      error = function(e)
        NA_real_
    )
  }
  
  summary_list <- list()
  pairwise_list <- list()
  
  for (index in indices) {
    dat <- data.frame(.group = as.character(df[[group]]), .value = df[[index]])
    
    dat <- dat[!is.na(dat$.group) &
                 is.finite(dat$.value), , drop = FALSE]
    
    dat$.group <- factor(dat$.group, levels = compar)
    
    summary_i <- dat |>
      dplyr::group_by(.group) |>
      dplyr::summarise(
        index = index,
        Mean = mean(.value),
        N = dplyr::n(),
        Sd = stats::sd(.value),
        .groups = "drop"
      ) |>
      dplyr::mutate(
        se = Sd / sqrt(N),
        lower = Mean - stats::qnorm(0.975) * se,
        upper = Mean + stats::qnorm(0.975) * se,
        CI95per = upper - lower
      ) |>
      dplyr::rename(!!group := .group)
    
    summary_list[[index]] <- summary_i
    
    groups_i <- unique(as.character(dat$.group))
    groups_i <- groups_i[!is.na(groups_i)]
    
    if (length(groups_i) < 2) {
      next
    }
    
    pairs_i <- t(utils::combn(groups_i, 2))
    
    pair_i <- data.frame(
      index = index,
      group1 = pairs_i[, 1],
      group2 = pairs_i[, 2],
      Kruskal = safe_kruskal(dat),
      Wilcoxon = NA_real_,
      stringsAsFactors = FALSE
    )
    
    for (j in seq_len(nrow(pair_i))) {
      x <- dat$.value[dat$.group == pair_i$group1[j]]
      
      y <- dat$.value[dat$.group == pair_i$group2[j]]
      
      pair_i$Wilcoxon[j] <- safe_wilcox(x, y)
    }
    
    pair_i$Wilcoxon.adjust <- stats::p.adjust(pair_i$Wilcoxon, method = p_adjust_method)
    
    # ggpubr / 기존 plotting code 호환용 별칭
    pair_i$p_value <- pair_i$Wilcoxon
    pair_i$p_adj <- pair_i$Wilcoxon.adjust
    pair_i$p.adj <- pair_i$Wilcoxon.adjust
    
    pairwise_list[[index]] <- pair_i
  }
  
  Total_result <- dplyr::bind_rows(summary_list)
  p_val_df <- dplyr::bind_rows(pairwise_list)
  
  list(
    Total_result = Total_result,
    p_val_df = p_val_df,
    summary = Total_result,
    pairwise = p_val_df
  )
}

#' Rarefaction curve data
#'
#' Original: swab_functions.R (see file header for source repository).
#' @param psdata See original script.
#' @param measures See original script.
#' @param depths See original script.
#' @export
calculate_rarefaction_curves <- function(psdata, measures, depths) {
  
  estimate_rarified_richness <- function(psdata, measures, depth) {
    if(max(sample_sums(psdata)) < depth) return()
    psdata <- prune_samples(sample_sums(psdata) >= depth, psdata)
    
    rarified_psdata <- rarefy_even_depth(psdata, depth, verbose = FALSE)
    
    alpha_diversity <- estimate_richness(rarified_psdata, measures = measures)
    
    # as.matrix forces the use of melt.array, which includes the Sample names (rownames)
    molten_alpha_diversity <- reshape2::melt(as.matrix(alpha_diversity), varnames = c('Sample', 'Measure'), value.name = 'Alpha_diversity')
    
    molten_alpha_diversity
  }
  
  names(depths) <- depths # this enables automatic addition of the Depth to the output by ldply
  rarefaction_curve_data <- plyr::ldply(depths, estimate_rarified_richness, psdata = psdata, measures = measures, .id = 'Depth', .progress = ifelse(interactive(), 'text', 'none'))
  
  # convert Depth from factor to numeric
  rarefaction_curve_data$Depth <- as.numeric(levels(rarefaction_curve_data$Depth))[rarefaction_curve_data$Depth]
  
  rarefaction_curve_data
}

# Source: CA_HV_reseq_R alpha_plot (Microbiome_Analysis_Functions.R) + alpha_plot2 (function_for_paper.R)
#   style = "hs" from KitHubb/HS_microbiome_meta alpha_vertical() (04_basic_analysis_with_glue_20261202.Rmd)
# [jbsm change] lab requests (2026-12-08):
#   - alpha_plot + alpha_plot2 merged; style = "hs" (default), "violin" (CA alpha_plot), "box" (alpha_plot2)
#   - pairwise Wilcoxon adjusted with p.adjust.method (default "BH"); "none" = raw p
#   - brackets stacked automatically above the data; KW label on top as "KW, p = 0.012 *"
#   - hide.ns = TRUE by default (only significant pairs shown)
#   - ylim / y_kruskal are optional (NULL = automatic)
#' Alpha diversity plot with Kruskal-Wallis and adjusted pairwise Wilcoxon
#'
#' Original: CA_HV_reseq_R alpha_plot + alpha_plot2 (merged); style "hs" from HS_microbiome_meta.
#' @param table Data frame from [create_alpha_diversity_df()].
#' @param x_ Group column.
#' @param y_ Index column (default "Shannon").
#' @param colx_ Kept for compatibility (not used).
#' @param ylim Optional upper y limit (lower limit 0). NULL = automatic.
#' @param y_kruskal Optional y position of the KW label. NULL = above the brackets.
#' @param col Group colours.
#' @param style "hs" (default), "violin" or "box".
#' @param p.adjust.method Adjustment for pairwise Wilcoxon (default "BH"; "none" = raw p).
#' @param hide.ns Show only significant pairs (default TRUE; FALSE shows all pairs).
#' @param step Bracket spacing as a fraction of the data range.
#' @param font_size Size (pt) of all text: axes and p-value labels.
#' @export
alpha_plot <- function(table, x_, y_ = "Shannon", colx_ = x_, ylim = NULL, y_kruskal = NULL,
                       col = c("#E31A1C", "#1F78B4", "#4D4D4D"),
                       style = c("hs", "violin", "box"), p.adjust.method = "BH",
                       hide.ns = TRUE, step = 0.11, font_size = 10) {
  style <- match.arg(style)
  table <- as.data.frame(table)
  if (!is.factor(table[[x_]])) table[[x_]] <- factor(table[[x_]])
  table[[x_]] <- droplevels(table[[x_]])
  Num <- nlevels(table[[x_]])

  stars <- function(p) dplyr::case_when(is.na(p) ~ "", p < 0.001 ~ "***", p < 0.01 ~ "**",
                                         p < 0.05 ~ "*", TRUE ~ "ns")
  fmt3 <- function(p) ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 3))

  # pairwise Wilcoxon (one test per pair, adjusted over all pairs)
  pairs <- utils::combn(levels(table[[x_]]), 2)
  st <- data.frame(group1 = pairs[1, ], group2 = pairs[2, ], stringsAsFactors = FALSE)
  st$p <- vapply(seq_len(ncol(pairs)), function(k) {
    a <- table[[y_]][table[[x_]] == pairs[1, k]]
    b <- table[[y_]][table[[x_]] == pairs[2, k]]
    tryCatch(suppressWarnings(stats::wilcox.test(a, b, exact = FALSE)$p.value), error = function(e) NA_real_)
  }, numeric(1))
  st$p.adj <- if (p.adjust.method == "none") st$p else stats::p.adjust(st$p, method = p.adjust.method)
  st$label <- paste0(if (p.adjust.method == "none") "p = " else "q = ", fmt3(st$p.adj), " ", stars(st$p.adj))
  if (hide.ns) st <- st[!is.na(st$p.adj) & st$p.adj < 0.05, , drop = FALSE]

  top <- max(table[[y_]], na.rm = TRUE)
  rng <- diff(range(table[[y_]], na.rm = TRUE))
  if (rng == 0) rng <- abs(top) + 1
  st$y.position <- top + rng * step * seq_len(nrow(st))
  kw_y <- if (is.null(y_kruskal)) top + rng * step * (nrow(st) + 1.5) else y_kruskal

  plot <- ggplot(table, aes(x = .data[[x_]], y = .data[[y_]]))
  if (style == "hs") {
    n_grp <- table %>% dplyr::count(.data[[x_]], name = "n_grp")
    vdat <- table[table[[x_]] %in% n_grp[[x_]][n_grp$n_grp >= 3], , drop = FALSE]
    plot <- plot +
      geom_violin(data = vdat, aes(fill = .data[[x_]]), width = .8, scale = "width", trim = TRUE,
                  alpha = .75, colour = NA, show.legend = FALSE) +
      geom_boxplot(width = .22, outlier.shape = NA, fill = "white", linewidth = .3) +
      geom_point(aes(colour = .data[[x_]]), position = position_jitter(width = .06, height = 0, seed = 42),
                 size = 1.2, alpha = .8, show.legend = FALSE) +
      theme_classic(base_size = font_size) +
      theme(text = element_text(colour = "black"),
            axis.text = element_text(colour = "black"),
            axis.line = element_line(linewidth = .4),
            axis.ticks = element_line(linewidth = .4),
            panel.border = element_rect(fill = NA, colour = "#737A80", linewidth = .35),
            legend.position = "none", axis.title.x = element_blank())
  } else {
    if (style == "violin") {
      plot <- plot +
        geom_violin(aes(fill = .data[[x_]], color = .data[[x_]]),
                    show.legend = FALSE, alpha = 0.6) +
        geom_jitter(aes(color = .data[[x_]]), width = 0.15, alpha = 0.3, size = 2) +
        geom_boxplot(aes(color = .data[[x_]]), show.legend = FALSE, outlier.shape = NA, width = 0.2)
    } else {
      plot <- plot +
        geom_boxplot(aes(fill = .data[[x_]], color = .data[[x_]]),
                     show.legend = FALSE, outlier.shape = NA, alpha = 0.6) +
        geom_jitter(aes(color = .data[[x_]]), width = 0.15, alpha = 0.6, size = 2)
    }
    plot <- plot +
      theme_test() +
      theme(text = element_text(size = 10),
            axis.text.x.bottom = element_text(angle = 45, hjust = 1.1, vjust = 0.9),
            legend.title = element_blank(),
            strip.background = element_blank(),
            legend.position = 'none',
            axis.title.x = element_blank()) +
      theme(legend.margin = margin(6, 6, 6, 6),
            legend.background = element_rect(fill = NA, color = NA)) +
      theme(plot.margin = unit(c(0, 0, 0, 0), "points"))
  }

  plot <- plot +
    scale_fill_manual(values = col) +
    scale_color_manual(values = col) +
    ylab(y_) +
    theme(axis.text = element_text(size = font_size), axis.title = element_text(size = font_size))

  if (nrow(st) > 0) {
    plot <- plot + ggpubr::stat_pvalue_manual(st, label = "label", y.position = "y.position",
                                              tip.length = 0, size = font_size / ggplot2::.pt, inherit.aes = FALSE)
  }
  if (Num >= 3) {
    kw_p <- tryCatch(stats::kruskal.test(table[[y_]] ~ table[[x_]])$p.value, error = function(e) NA_real_)
    kw_lab <- paste0("KW, p ", ifelse(kw_p < 0.001, "< 0.001", paste0("= ", fmt3(kw_p))), " ", stars(kw_p))
    plot <- plot + annotate("text", x = (Num + 1) / 2, y = kw_y, label = kw_lab, size = font_size / ggplot2::.pt)
  }
  upper <- max(c(kw_y + rng * step * 0.6, ylim))
  lower <- if (is.null(ylim)) NA else 0
  plot + coord_cartesian(ylim = if (is.null(ylim)) NULL else c(lower, upper)) +
    scale_y_continuous(expand = expansion(mult = c(0.03, 0.03)),
                       limits = if (is.null(ylim)) c(NA, upper) else NULL)
}
