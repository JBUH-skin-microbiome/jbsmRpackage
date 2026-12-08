#' jbsmRpackage: JBUH Skin Microbiome R Utilities
#'
#' Lab analysis functions collected from KitHubb/Functions_for_Microbiome
#' (260622), CA_HV_reseq_R, MockITS and Swab_comparison. Function code is kept
#' as in the original scripts; every change is marked with `# [jbsm fix]`.
#'
#' @keywords internal
#' @import phyloseq
#' @import ggplot2
#' @import dplyr
#' @import vegan
#' @import ggpubr
#' @import officer
#' @import patchwork
#' @importFrom magrittr %>%
#' @importFrom rlang .data := sym
#' @importFrom glue glue
#' @importFrom ggtext element_markdown
#' @importFrom ggrepel geom_text_repel
#' @importFrom RColorBrewer brewer.pal
#' @importFrom grDevices colorRampPalette
#' @importFrom broom tidy
#' @importFrom tibble column_to_rownames rownames_to_column tibble
#' @importFrom stringr str_length str_replace_all
#' @importFrom tidyr pivot_longer
#' @importFrom stats aggregate anova as.formula hclust kruskal.test median
#'   p.adjust pairwise.wilcox.test qnorm reorder sd setNames wilcox.test na.omit
#' @importFrom methods as
#' @importFrom stats as.dist reformulate
#' @importFrom utils capture.output head sessionInfo write.csv
"_PACKAGE"

# Column names used inside dplyr/ggplot2 calls of the original functions
utils::globalVariables(c(
  ".group",
  ".value",
  ".",
  "..p.format..",
  "ASV",
  "Abund",
  "Abundance",
  "Abundance2",
  "Axis.1",
  "Axis.2",
  "BH_DA",
  "BH_threshold",
  "DA",
  "Explained",
  "Feature ID",
  "Genus",
  "Group",
  "MMS_Abundance",
  "Mean",
  "MeanAbundance",
  "N",
  "Other_taxa",
  "P.val",
  "Phylum",
  "Pr(>F)",
  "R2",
  "Sample",
  "SampleAbundance",
  "SampleID",
  "Sd",
  "Se",
  "Sequence",
  "Species",
  "Value",
  "Variable",
  "absolute_qPCR_NGS_difference_pct_point",
  "absolute_qPCR_NGS_relative_deviation_pct",
  "adjusted_p_value",
  "alpha_val",
  "ci_lower",
  "ci_upper",
  "color",
  "color_var",
  "diff_abn",
  "diff_robust_abn",
  "direct",
  "fil",
  "fold_threshold",
  "group",
  "is_other",
  "label",
  "log2fold_1_2",
  "log_2_fold_change",
  "log_fold_change",
  "lower",
  "new_col",
  "ngs_relative_abundance",
  "p.label",
  "p.value",
  "p_value",
  "plot_p",
  "qPCR_relative_abundance",
  "q_value",
  "relative_abundance",
  "sample_id",
  "se",
  "significance",
  "standard_error",
  "sum.Abundance",
  "tax",
  "taxon",
  "taxonomic_rank",
  "test",
  "test_statistic_W",
  "threshold",
  "upper",
  "value",
  "x",
  "xend",
  "y",
  "yend"
))
