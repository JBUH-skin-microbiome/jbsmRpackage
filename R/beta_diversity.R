# Functions are kept as in the original scripts.
#   [jbsm fix]    = error / bug fix (approved)
#   [jbsm change] = change requested by the lab (duplicate merge, new option)
# Source of each function is noted in its roxygen header.

#' PCoA plots with PERMANOVA, ANOSIM, PERMDISP
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param phyloseq See original script.
#' @param type See original script.
#' @param shap See original script.
#' @param seed See original script.
#' @param plot See original script.
#' @param SampleID See original script.
#' @param type_col See original script.
#' @param col_inout See original script.
#' @param col_right_left See original script.
#' @param indices See original script.
#' @param covariates Optional adjustment variables, e.g. c("Age", "Sex").
#' @param strata Optional column for restricted permutations (e.g. "SubjectID").
#' @param nperm Number of permutations (PERMANOVA and PERMDISP).
#' @param by Passed to vegan::adonis2 ("terms" or "margin").
#' @param axis_style "paper" (default: no ticks/values, axis titles at bottom-left) or "default" (original axes).
#' @param font_size Size (pt) of all text: axes, legend and the statistics label.
#' @export
# [jbsm change] lab request: PERMANOVA + PERMDISP only (ANOSIM removed),
#   optional covariates / strata, permutation number as argument (default 9999).
beta_plot <- function(phyloseq, type, shap=NULL, seed=42, plot="PCoA", 
                      SampleID = "SampleID", type_col, 
                      col_inout = c("out"),
                      col_right_left =c("right"), 
                      indices =  c("bray", "jaccard", "unifrac", "wunifrac"),
                      covariates = NULL, strata = NULL, nperm = 9999, by = "terms",
                      axis_style = c("paper", "default"), font_size = 10) { 
  axis_style <- match.arg(axis_style)
  
  # Function to round p-values
  value <- function(val) {
    if (val > 0.05) {
      val2 = round(val, 3)
    } else if (val <= 0.05 & val > 0.001) {
      val2 = round(val, 3)
    } else if (val <= 0.001) {
      val2 = "<0.001"
    }
    return(val2)
  }
  
  
  # Function to extract variable name
  out_name <- function(v1) {
    deparse(substitute(v1))
  }
  
  
  plots <- list()
  result_list <- list()
  
  for (index in indices){
    
    set.seed(seed)
    x.dist <- phyloseq::distance(phyloseq, method = index)
    dist <- out_name(x.dist)
    meta <- phyloseq %>% sample_data %>% data.frame
    
    # PERMANOVA
    set.seed(seed)
    # [jbsm change] covariates are added after `type`; use by = "margin" for covariate-adjusted effect of `type`
    rhs <- paste(c(type, covariates), collapse = " + ")
    strata_vec <- if (is.null(strata)) NULL else meta[[strata]]
    Perm <- adonis2(as.formula (glue("{dist} ~ {rhs}")), data=data.frame(sample_data(phyloseq)),
                    permutations=nperm, method=index, by = by, strata = strata_vec)
    Perm.p <- value(Perm$`Pr(>F)`[1])
    Perm.R2 = round(Perm$R2[1], 3)
    
    # PERMDISP (beta dispersion test)
    # [jbsm change] permutest() so that nperm is used (anova() ignored permutations)
    set.seed(seed)
    PMD <- permutest(betadisper(x.dist, data.frame(sample_data(phyloseq))[, type]),  permutations = nperm)$tab
    PMD.p <- value(PMD$`Pr(>F)`[1])
    PMD.f <- value(PMD$F[1])
    
    
    # arrange result 
    result<- data.frame(
      Statistical.test = c("PERMANOVA", "PERMDISP"),
      DF = c(Perm$Df[1], PMD$Df[1]),
      Sum.Sq = c(Perm$SumOfSqs[1], PMD$`Sum Sq`[1]),
      Mean.Sq = c(NA, PMD$`Mean Sq`[1]),
      F.Statist = c(Perm$F[1], PMD$F[1]),
      R.Squared = c(Perm.R2, NA),
      P.value = c(Perm$`Pr(>F)`[1], PMD$`Pr(>F)`[1])
    )    
    result_list[[index]] <- result
    attr(result_list[[index]], "adonis2") <- Perm  # [jbsm change] full PERMANOVA table (all terms)
    
    
    
    # Ordinate
    set.seed(seed)
    ord <- ordinate(phyloseq, plot, index)
    pcoa_df <- data.frame(meta, ord$vectors[, 1:2])
    PC1 <- round(ord$values["Relative_eig"][1,] * 100, 1)
    PC2 <- round(ord$values["Relative_eig"][2,] * 100, 1)

    Title <- switch(index,bray="Bray-curtis",
                    jaccard="Jaccard",
                    unifrac="Unweighted UniFrac",
                    wunifrac = "Weighted UniFrac")
    
    # 4 .draw beta plot 
    main.plot <- pcoa_df %>%
      ggplot(aes(x = Axis.1, y=Axis.2)) +
      geom_vline(xintercept = 0, colour = "grey80") +
      geom_hline(yintercept = 0, colour = "grey80") +
      geom_point(aes_string(shape = shap, color=type),alpha = 0.5, size=2) +
      stat_ellipse(aes_string(color= type) ) +
      scale_color_manual(values = type_col) +
      labs(y = paste0("PCoA2 (", PC2, "%)"), 
           x = paste0("PCoA1 (", PC1, "%)")
           ) +
  # [jbsm change] all text the same size (font_size, pt); was size = 2 (~5.7 pt)
  annotate("text", hjust = 0, vjust = -0.3, x = -Inf, y = -Inf, size = font_size / ggplot2::.pt,
               label = paste0("    ", Title,
                              '\n    PERMANOVA: R2 = ', Perm.R2, ', p-value = ', Perm.p,
                              '\n    Betadisper: F = ', PMD.f, ', p-value = ', PMD.p)) +
      theme_test(base_size = font_size) +
      theme(axis.text = element_text(size = font_size), axis.title = element_text(size = font_size),
            legend.text = element_text(size = font_size)) +
      theme(plot.caption = element_text(hjust = 0))+
      theme(plot.caption = element_markdown(),
            aspect.ratio = 1,
            legend.title = element_blank(),
            legend.margin = margin(6, 6, 6, 6),
            legend.background = element_rect(fill = NA, color = NA),
            plot.margin = unit(c(0, 0, 0, 0), "points"))

    
    if (col_inout == "in" & col_right_left == "right" ){
      main.plot <- main.plot + theme(
        legend.position = c(1, 1 ),
        legend.justification = c("right", "top"),
        legend.box.just = "right"
      )  
    } else if(col_inout == "in" & col_right_left == "left" ){
      main.plot <- main.plot + theme(
        legend.position = c(0, 1),
        legend.justification = c("left", "top"),
        legend.box.just = "left"
      )  
    }
    
    # [jbsm change] axis_style = "paper": no ticks / tick values, axis titles at the bottom-left corner
    if (axis_style == "paper") {
      main.plot <- main.plot + theme(
        axis.text = element_blank(), axis.ticks = element_blank(),
        axis.title.x = element_text(hjust = 0, margin = margin(t = 2)),
        axis.title.y = element_text(hjust = 0, margin = margin(r = 2)))
    }

    assign(paste0(index, "_p"), main.plot) 
    plots[[index]] <- main.plot
  }
  
  
  plot_list <- lapply(indices, function(index) {
    get(paste0(index, "_p")) # envir = parent.frame()
  })
  # ggarrange를 사용하여 plot을 배열
  plots[["Total"]] <- ggarrange(plotlist = plot_list, ncol = 2, nrow = 2)
  # plots[["Total"]] <- ggarrange(bray_p, jaccard_p, unifrac_p, wunifrac_p, ncol = 2, nrow = 2)
  
  out <- list(plots = plots, results = result_list)
  return(out)
}

#' PCoA plots with envfit vectors and PERMANOVA by terms
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param phyloseq See original script.
#' @param type See original script.
#' @param shap See original script.
#' @param seed See original script.
#' @param plot See original script.
#' @param SampleID See original script.
#' @param type_col See original script.
#' @param col_inout See original script.
#' @param col_right_left See original script.
#' @param indices See original script.
#' @param envfit See original script.
#' @param PERMANOVA See original script.
#' @param formula See original script.
#' @export
beta_plot.envfit <- function(phyloseq, type, shap = NULL, seed = 42, plot = "PCoA", 
                             SampleID = "SampleID", type_col, 
                             col_inout = c("out"),
                             col_right_left = c("right"),
                             indices = c("bray", "jaccard", "unifrac", "wunifrac"),
                             envfit = FALSE, PERMANOVA = FALSE,
                             formula = NULL) {
  
  
  value <- function(val) {
    if (val > 0.05) {
      val2 = round(val, 3)
    } else if (val <= 0.05 & val > 0.001) {
      val2 = round(val, 3)
    } else if (val <= 0.001) {
      val2 = "<0.001"
    }
    return(val2)
  }
  
  plots <- list()
  result_list <- list()
  permanova_out <- list()
  
  for (index in indices) {
    set.seed(seed)
    x.dist <- phyloseq::distance(phyloseq, method = index)
    meta <- data.frame(sample_data(phyloseq))
    
    # PERMANOVA for pairwise group comparison (used for caption)
    Perm <- adonis2(as.formula(glue("x.dist ~ {type}")), data = meta, permutations = 9999, method = index)
    Perm.p <- value(Perm$`Pr(>F)`[1])
    Perm.R2 <- round(Perm$R2[1], 3)
    
    # ANOSIM
    Ans <- anosim(x.dist, meta[[type]], permutations = 9999)
    Ans.p <- value(Ans$signif[1])
    Ans.R <- round(Ans$statistic, 3)
    
    # PERMDISP (beta dispersion test)
    PMD <- anova(betadisper(x.dist, meta[[type]]), permutations = 9999)
    PMD.p <- value(PMD$`Pr(>F)`[1])
    PMD.f <- value(PMD$`F value`[1])
    
    result_list[[index]] <- data.frame(
      Statistical.test = c("PERMANOVA", "ANOSIM", "PERMDISP"),
      DF = c(Perm$Df[1], NA, PMD$Df[1]),
      Sum.Sq = c(Perm$SumOfSqs[1], NA, PMD$`Sum Sq`[1]),
      Mean.Sq = c(NA, NA, PMD$`Mean Sq`[1]),
      F.Statist = c(Perm$F[1], NA, PMD$`F value`[1]),
      R.Squared = c(Perm.R2, Ans.R, NA),
      P.value = c(Perm$`Pr(>F)`[1], Ans$signif[1], PMD$`Pr(>F)`[1])
    )
    
    ord <- ordinate(phyloseq, plot, index)
    pcoa_df <- data.frame(meta, ord$vectors[, 1:2])
    PC1 <- round(ord$values["Relative_eig"][1,] * 100, 1)
    PC2 <- round(ord$values["Relative_eig"][2,] * 100, 1)
    
    Title <- switch(index,
                    bray = "Bray-curtis",
                    jaccard = "Jaccard",
                    unifrac = "Unweighted UniFrac",
                    wunifrac = "Weighted UniFrac")
    
    main.plot <- ggplot(pcoa_df, aes(x = Axis.1, y = Axis.2)) +
      geom_vline(xintercept = 0, colour = "grey80") +
      geom_hline(yintercept = 0, colour = "grey80") +
      geom_point(aes_string(shape = shap, color = type), alpha = 0.5, size = 2) +
      stat_ellipse(aes_string(color = type)) +
      scale_color_manual(values = type_col) +
      labs(y = paste0("PCoA2 (", PC2, "%)" ), x = paste0("PCoA1 (", PC1, "%)")) +
      annotate("text", hjust = 0, vjust = -1, x = -Inf, y = -Inf, size = 2,
               label = paste0("    ", Title,
                              '\n    PERMANOVA: R2 = ', Perm.R2, ', p-value = ', Perm.p,
                              '\n    ANOSIM: R = ', Ans.R, ', p-value = ', Ans.p,
                              '\n    PERMADISP: F = ', PMD.f, ', p-value = ', PMD.p)) +
      theme_test() +
      theme(plot.caption = element_text(hjust = 0))+
      theme(plot.caption = element_markdown(),
            aspect.ratio = 1,
            legend.title = element_blank(),
            legend.margin = margin(6, 6, 6, 6),
            legend.background = element_rect(fill = NA, color = NA),
            plot.margin = unit(c(0, 0, 0, 0), "points"))
    
    #### Envfit #### 
    if (envfit && !is.null(formula)) {
      envfir_matrix <- ord$vectors[, 1:2]
      
      set.seed(seed)
      envfit_result <- vegan::envfit(as.formula(glue("envfir_matrix ~ {formula}")),data = meta,
                                     permutations = 9999)
      
      # Numeric variable
      arrow_df <- as.data.frame(scores(envfit_result, display = "vectors"))
      arrow_df$Variable <- rownames(arrow_df)
      colnames(arrow_df)[1:2] <- c("Axis.1", "Axis.2")
      # Category variable
      centroid_df <- as.data.frame(scores(envfit_result, display = "factors"))
      centroid_df$Variable <- rownames(centroid_df)
      colnames(centroid_df)[1:2] <- c("Axis.1", "Axis.2")
      
      
      # Plot
      main.plot <- main.plot +
        # Line
        geom_segment(data = arrow_df, aes(x = 0, y = 0, xend = Axis.1, yend = Axis.2),
                     arrow = arrow(length = unit(0.2, "cm")), color = "blue", linewidth = 0.4) +
        geom_text_repel(data = arrow_df, aes(x = Axis.1, y = Axis.2, label = Variable), color = "blue", size = 3) +
        # Point
        geom_point(data = centroid_df, aes(x = Axis.1, y = Axis.2), shape = 17, size = 2.5, color = "black") +
        geom_text_repel(data = centroid_df, aes(x = Axis.1, y = Axis.2, label = Variable), size = 3, color = "black", fontface = "italic")
      
      result_list[[index]]$Envfit <- envfit_result
      
    }
    
    
    
    
    ## Plot 정렬
    if (col_inout == "in" & col_right_left == "right") {
      main.plot <- main.plot + theme(legend.position = c(1, 1), legend.justification = c("right", "top"), legend.box.just = "right")
    } else if (col_inout == "in" & col_right_left == "left") {
      main.plot <- main.plot + theme(legend.position = c(0, 1), legend.justification = c("left", "top"), legend.box.just = "left")
    }
    
    plots[[index]] <- main.plot
    
    
    #### Global PERMANOVA by terms ####
    if (PERMANOVA && !is.null(formula)) {
      full_formula <- as.formula(paste0("x.dist ~ ", formula))
      full_perm <- adonis2(full_formula, data = meta, permutations = 9999, method = index, by = "terms")
      perma.df <- data.frame(
        Group = rownames(full_perm)[1:(nrow(full_perm)-1)],
        R2 = full_perm$R2[1:(nrow(full_perm)-1)],
        P.val = full_perm$`Pr(>F)`[1:(nrow(full_perm)-1)]
      ) %>%
        mutate(
          Explained = R2 * 100,
          p.label = ifelse(P.val < 0.001, "p<0.001", paste0("p=", round(P.val, 3))),
          significance = ifelse(P.val < 0.05, "Significant", "Not Significant")
        )
      perma.df.forplot <- perma.df[perma.df$Group != "Residual", ]
      bar <- ggplot(perma.df.forplot, aes(x = reorder(Group, Explained), y = Explained, fill = significance)) +
        geom_col(width = 0.7) +
        scale_fill_manual(values = c("Significant" = "coral", "Not Significant" = "grey")) +
        geom_text(aes(label = p.label), hjust = -0.1, size = 4.2) +
        coord_flip() +
        scale_y_continuous(limits = c(0, max(perma.df.forplot$Explained) + 2), expand = c(0, 0)) +
        theme_minimal(base_size = 14) +
        labs(y = expression("PERMANOVA R"^2), x = NULL) +
        theme(axis.text.y = element_text(size = 12), axis.text.x = element_text(size = 12),
              panel.grid.major.y = element_blank(), panel.grid.minor.x = element_blank(),
              plot.margin = margin(10, 30, 10, 10))
      
      permanova_out[[index]] <- list(plot = bar, table = perma.df)
    }
  }
  
  plots[["Total"]] <- ggarrange(plotlist = plots[indices], ncol = 2, nrow = 2)
  
  return(list(plots = plots, results = result_list, permanova = permanova_out))
}

#' PERMANOVA for one distance (strata = SubjectID if present)
#'
#' Original: swab_functions.R (see file header for source repository).
#' @param physeq See original script.
#' @param index See original script.
#' @param group_var See original script.
#' @param seed See original script.
#' @export
run_beta_stats <- function(physeq, index = "bray", group_var = "Site2", seed = 42) {
  set.seed(seed)
  dist_obj <- phyloseq::distance(physeq, method = index)
  meta <- as(sample_data(physeq), "data.frame")
  
  # PERMANOVA
  permanova <- adonis2(as.formula(paste("dist_obj ~", group_var)),
                       data = meta, permutations = 9999, 
                       method = index, 
                       strata = meta[["SubjectID"]]) ############
  p_perm <- format_pval(permanova$`Pr(>F)`[1])
  r2_perm <- round(permanova$R2[1], 3)
  
  list(
    dist = dist_obj,
    permanova = list(p = p_perm, R2 = r2_perm)
    
  )
}

#' PCoA with envfit taxa arrows (Swab)
#'
#' Original: swab_functions.R (see file header for source repository).
#' @param physeq See original script.
#' @param sample_id See original script.
#' @param group_var See original script.
#' @param color_var See original script.
#' @param shape_var See original script.
#' @param index See original script.
#' @param levels_skin See original script.
#' @param seed See original script.
#' @export
plot_pcoa <- function(physeq, sample_id = "SampleID", group_var = "Site2", 
                      color_var = "Skin.type", shape_var = "Site2", index = "bray",
                      levels_skin = c("Dry", "Moist", "Sebaceous"),
                      seed = 42) {
  stats <- run_beta_stats(physeq, index, group_var, seed)
  ord <- ordinate(physeq, method = "PCoA", distance = index)
  eig <- ord$values$Relative_eig
  PC1 <- round(eig[1] * 100, 1)
  PC2 <- round(eig[2] * 100, 1)
  
  mat <- as.data.frame(ord$vectors[, 1:2])
  mat[[sample_id]] <- rownames(mat)
  meta <- sample_data(physeq) |> data.frame()
  df <- merge(meta, mat, by = "row.names")
  
  if ("Skin.type" %in% colnames(df)) df$Skin.type <- factor(df$Skin.type, levels = levels_skin)  # [jbsm fix] error when Skin.type column is absent
  set.seed(seed)
  envfit_df <- extract_envfit_vectors(ord_vectors = ord$vectors[, 1:2], physeq = physeq)
  
  envfit_df2 <- envfit_df[envfit_df$p.adj <= 0.001 & envfit_df$r2 >=0.1,  ]
  p <- ggplot(df, aes(x = Axis.1, y = Axis.2)) +
    geom_vline(xintercept = 0, color = "grey80") +
    geom_hline(yintercept = 0, color = "grey80") +
    geom_point(aes_string(shape = shape_var, color = color_var),
               size = 2.5,
               alpha = 0.7) +
    scale_color_manual(values = c("#efba61", "#009999", "#E56666", "#8eb1c1")) +
    scale_shape_manual(values = c(17, 16, 17, 16, 17, 16, 3, 4, 17)) +
    labs(x = paste0("PCoA1 (", PC1, "%)"),
         y = paste0("PCoA2 (", PC2, "%)")) +
    theme_test() +
    theme(
      legend.title = element_blank(),
      aspect.ratio = 1,
      plot.caption = element_markdown(),
      legend.position = "right",
      plot.margin = unit(rep(0, 4), "points")
    ) +
    geom_segment(
      data = envfit_df2,
      aes(
        x = 0,
        xend = Axis.1 / 2,
        y = 0,
        yend = Axis.2 / 2
      ),
      arrow = arrow(length = unit(0.25, "cm")),
      color = "grey20"
    ) +
    ggrepel::geom_text_repel(data = envfit_df2,
                             aes(x = Axis.1 / 2, y = Axis.2 / 2, label = Species),
                             size = 3)
  
  
  
  out = list(
    plot = p, 
    envfit_res = envfit_df,
    permanova = stats
  )
  return(out)
}

#' Taxa envfit vectors on ordination
#'
#' Original: swab_functions.R (see file header for source repository).
#' @param ord_vectors See original script.
#' @param physeq See original script.
#' @param sig_level See original script.
#' @export
extract_envfit_vectors <- function(ord_vectors, physeq, sig_level = 0.05) {
  set.seed(42)
  otu_env <- as(otu_table(physeq), "matrix")
  if (taxa_are_rows(physeq)) otu_env <- t(otu_env)  # [jbsm fix] envfit needs samples as rows (error when taxa_are_rows = TRUE)
  fit <- vegan::envfit(ord_vectors, otu_env, perm = 9999)
  arrows <- as.data.frame(fit$vectors$arrows * sqrt(fit$vectors$r))
  arrows$p.val <- fit$vectors$pvals
  arrows$r2 <- fit$vectors$r
  arrows$p.adj <- p.adjust(arrows$p.val, method = "BH")  # [jbsm fix] adjust over all taxa, then filter (was adjusted only among p < sig_level)
  sig <- arrows[arrows$p.val < sig_level, , drop = FALSE]
  tax <- as.data.frame(tax_table(physeq))
  sig$Feature <- rownames(sig)
  merged <- merge(sig, tax[, "Species", drop = FALSE], by.x = "Feature", by.y = "row.names")
  tibble::column_to_rownames(merged, var = "Feature")
}

#' Dendrogram of group centroids
#'
#' Original: swab_functions.R (see file header for source repository).
#' @param physeq See original script.
#' @param group_var See original script.
#' @param dist_method See original script.
#' @param hclust_method See original script.
#' @param seed See original script.
#' @export
dendrogram_group_centroid <- function(physeq, 
                                      group_var = "Site2",
                                      dist_method = "bray",
                                      hclust_method = "complete",
                                      seed = 42) {
  set.seed(seed)
  
  # OTU/ASV 테이블 추출
  otu <- data.frame(otu_table(physeq))
  if (taxa_are_rows(physeq)) {
    otu <- as.data.frame(t(otu))  # [jbsm fix] t() returned a matrix, so otu$Group failed
  }
  
  # 메타데이터 병합
  meta <- sample_data(physeq) |> data.frame()
  if (!(group_var %in% colnames(meta))) {
    stop(paste0("'", group_var, "' not found in sample_data"))
  }
  otu$Group <- meta[[group_var]]
  group_levels <- unique(meta[[group_var]])  # [jbsm fix] was hard-coded Site2
  
  # 그룹별 평균 산출
  group_mean <- otu %>%
    group_by(Group) %>%
    summarise(across(where(is.numeric), mean), .groups = "drop") %>%
    tibble::column_to_rownames("Group")
  
  # 거리 행렬 계산
  # dist_mat <- vegan::vegdist(group_mean, method = dist_method)
  if (dist_method %in% c("wunifrac", "unifrac")) {
    dist_mat <- phyloseq::distance(physeq, method = dist_method)
    dist_mat <- as.matrix(dist_mat)
    
    group_dist <- matrix(
      NA,
      nrow = length(group_levels),
      ncol = length(group_levels),
      dimnames = list(group_levels, group_levels)
    )
    
    for (i in group_levels) {
      for (j in group_levels) {
        samp_i <- rownames(meta[meta[[group_var]] == i, ])  # [jbsm fix]
        samp_j <- rownames(meta[meta[[group_var]] == j, ])  # [jbsm fix]
        
        group_dist[i, j] <- mean(dist_mat[samp_i, samp_j])
      }
    }
    dist_mat.out <- group_dist %>% as.dist()
    
  } else {
    dist_mat.out <- vegan::vegdist(group_mean, method = dist_method)
  }
  
  
  # 계층적 군집화 및 덴드로그램 데이터 변환
  hc <- hclust(dist_mat.out, method = hclust_method)
  dd <- ggdendro::dendro_data(hc)
  
  # 시각화
  p <- ggplot() +
    geom_segment(data = dd$segments,
                 aes(x = x, y = y, xend = xend, yend = yend)) +
    # geom_text(data = dd$labels,
    #           aes(x = x, y = y - 0.05 * max(dd$segments$y), label = label),
    #           angle = 90, hjust = 1, size = 3) +
    labs(# title = paste("Hierarchical Clustering (", dist_method, ")", sep = ""),
      x = NULL, 
      y = "Distance") +
    theme_minimal()
  
  
  return(out = list(plot = p, 
                    dendrogram = hc))
}

#' Tidy pairwiseAdonis result
#'
#' Original: swab_functions.R (see file header for source repository).
#' @param pwres See original script.
#' @export
pairwise_adonis_to_df <- function(pwres) {
  # 이름이 "parent_call"인 건 제외
  result_names <- names(pwres)[-1]
  
  # 각 비교 결과를 데이터프레임으로 변환
  df_list <- lapply(result_names, function(name) {
    res <- as.data.frame(pwres[[name]])
    res$Comparison <- name
    res
  })
  
  # 전체 병합
  all_df <- do.call(rbind, df_list)
  
  # Comparison 열을 맨 앞으로 정렬
  all_df <- all_df[, c("Comparison", setdiff(colnames(all_df), "Comparison"))]
  
  # "Model" 행만 추출
  final_df <- all_df %>%
    filter(grepl("^Model", rownames(.))) %>%
    mutate(FDR = p.adjust(`Pr(>F)`, method = "fdr"))
  
  return(final_df)
}

#' Pairwise PERMANOVA for several distances (pairwiseAdonis)
#'
#' Original: ca_functions.R (see file header for source repository).
#' @param phyloseq See original script.
#' @param type See original script.
#' @param seed See original script.
#' @param indices See original script.
#' @export
phy_pairwisepermavnoa <- function(phyloseq, 
                                  type,
                                  seed = 42,
                                  indices =  c("bray", "jaccard", "unifrac", "wunifrac")){
  
  out_name <- function(v1) {
    deparse(substitute(v1))
  }
  
  set.seed(seed)
  out_list <- list()
  for (index in indices){
    x.dist <- phyloseq::distance(phyloseq, method = index)
    dist <- out_name(x.dist)
    meta <- phyloseq %>% sample_data %>% data.frame
    
    # PERMANOVA
    set.seed(seed)
    if (!requireNamespace("pairwiseAdonis", quietly = TRUE)) stop("Install pairwiseAdonis: devtools::install_github('pmartinezarbizu/pairwiseAdonis/pairwiseAdonis')")  # [jbsm fix]
    out <- pairwiseAdonis::pairwise.adonis(x.dist, 
                           meta[, type],
                           perm = 9999,
                           p.adjust.m = "BH", 
    )
    out$Index <- index
    out_list[[index]] <- out
    
  }
  out_list
  out_df <- dplyr::bind_rows(out_list, .id = "Index")
  return(out_df)
}
