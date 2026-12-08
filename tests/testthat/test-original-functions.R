# Smoke tests on phyloseq::GlobalPatterns
suppressPackageStartupMessages(library(phyloseq))
data("GlobalPatterns", package = "phyloseq")
gp <- subset_samples(GlobalPatterns, SampleType %in% c("Feces", "Skin", "Tongue"))
gp <- prune_taxa(names(sort(taxa_sums(gp), decreasing = TRUE))[1:300], gp)
sample_data(gp)$Subject <- rep(c("A", "B", "C"), length.out = nsamples(gp))
sample_data(gp)$Age <- seq(20, by = 3, length.out = nsamples(gp))
gp2 <- subset_samples(gp, SampleType %in% c("Feces", "Tongue"))
glom <- tax_glom(gp, "Genus")
rel <- transform_sample_counts(glom, function(x) x / sum(x))
melt <- psmelt(rel)
top <- names(sort(taxa_sums(rel), decreasing = TRUE))[1:8]
quiet <- function(x) suppressWarnings(suppressMessages(x))
built <- function(p) expect_s3_class(quiet(ggplot2::ggplot_build(p)), "ggplot_built")

test_that("alpha diversity", {
  a <- quiet(create_alpha_diversity_df(gp))
  expect_equal(nrow(a), nsamples(gp))
  g3 <- gp; sample_names(g3) <- paste0(seq_len(nsamples(g3)), "-S")
  expect_false(anyNA(quiet(create_alpha_diversity_df(g3))$Observed))
  built(alpha_plot(a, "SampleType"))
  built(alpha_plot(a, "SampleType", "Observed", ylim = 400, style = "box", hide.ns = TRUE))
  built(alpha_plot(a, "SampleType", p.adjust.method = "none"))
  built(alpha_plot(a, "SampleType", style = "violin", ylim = 8, y_kruskal = 7.5))
  pb <- quiet(ggplot2::ggplot_build(alpha_plot(a, "SampleType")))
  labs_txt <- unlist(lapply(pb$data, function(d) if ("label" %in% names(d)) as.character(d$label)))
  expect_true(any(grepl("^KW, p ", labs_txt)))
  r <- quiet(alpha_df(a, "SampleType"))
  expect_true(all(c("Wilcoxon", "Wilcoxon.adjust") %in% colnames(r$p_val_df)))
  rc <- quiet(calculate_rarefaction_curves(gp, "Observed", c(1000, 5000)))
  expect_true("Alpha_diversity" %in% colnames(rc))
})

test_that("beta diversity", {
  b <- quiet(beta_plot(gp, "SampleType", type_col = c("red", "blue", "grey"),
                       indices = c("bray", "wunifrac"), nperm = 99))
  expect_equal(b$results$bray$Statistical.test, c("PERMANOVA", "PERMDISP"))
  bp <- quiet(beta_plot(gp, "SampleType", type_col = c("red", "blue", "grey"), indices = "bray",
                        nperm = 99, axis_style = "paper"))
  expect_true(inherits(bp$plots$bray$theme$axis.text, "element_blank"))
  b2 <- quiet(beta_plot(gp, "SampleType", type_col = c("red", "blue", "grey"), indices = "bray",
                        covariates = "Age", strata = "Subject", nperm = 99, by = "margin"))
  expect_equal(rownames(attr(b2$results$bray, "adonis2"))[1:2], c("SampleType", "Age"))
  e <- quiet(beta_plot.envfit(gp, "SampleType", type_col = c("red", "blue", "grey"),
                              indices = "bray", PERMANOVA = TRUE, formula = "SampleType"))
  expect_true("bray" %in% names(e$permanova))
  ef <- quiet(extract_envfit_vectors(cmdscale(phyloseq::distance(gp, "bray"), k = 2), gp))
  expect_true(all(c("p.val", "p.adj") %in% colnames(ef)))
  expect_s3_class(quiet(dendrogram_group_centroid(gp, group_var = "SampleType"))$dendrogram, "hclust")
})

test_that("taxa composition", {
  expect_true(is.data.frame(quiet(Abund_cal(glom, "Phylum", "SampleType"))))
  expect_true("Total (%)" %in% colnames(quiet(Taxa_composition_table(gp, "Phylum", "SampleType"))))
  built(quiet(taxa_plot(melt, "Genus", top, "Sample", phylum_or = "Firmicutes"))$plot)
  th <- quiet(taxa_plot(melt, "Genus", top, "Sample", palette = "hs"))
  built(th$plot)
  expect_false(is.null(names(th$color)))
  expect_equal(unname(th$color["Other"]), "#D9DDE0")
  expect_error(taxa_plot(melt, "Genus", top, "Sample", palette = "nope"), "Unknown palette")
})

test_that("differential abundance", {
  m3 <- quiet(mean_plot(melt, "Genus", top, "SampleType", c("red", "blue", "grey")))
  expect_true(inherits(m3$plot, "patchwork"))
  sp <- psmelt(transform_sample_counts(gp, function(x) x / sum(x)))
  sp$Genus[is.na(sp$Genus)] <- paste(sp$Family[is.na(sp$Genus)], sp$Order[is.na(sp$Genus)], "Unclassified")
  sp$Species[is.na(sp$Species)] <- paste(sp$Genus[is.na(sp$Species)], "sp")
  topsp <- names(sort(taxa_sums(gp), decreasing = TRUE))[1:6]
  expect_true(inherits(quiet(mean_plot.sp(sp, "Species", topsp, "SampleType", c("red", "blue", "grey")))$plot, "patchwork"))
  p <- quiet(Calculate_P_Values_sample_based(glom, "Phylum", "SampleType"))
  expect_true(all(p$Comparison %in% c("Skin vs Feces", "Tongue vs Feces", "Tongue vs Skin")))
  built(quiet(volcano_by_rank(gp2, "Genus", "SampleType", "Feces", "Tongue"))$q_plot)
  built(quiet(volcano_plot(tax_glom(gp2, "Genus"), "Genus", "SampleType", "Feces", "Tongue"))$Original)
  res <- data.frame(taxon = c("549656", "331820"), lfc_SampleTypeTongue = c(2, -1.5),
                    se_SampleTypeTongue = 0.3, W_SampleTypeTongue = 3,
                    p_SampleTypeTongue = c(0.001, 0.02), q_SampleTypeTongue = c(0.003, 0.04),
                    diff_SampleTypeTongue = TRUE, diff_robust_SampleTypeTongue = TRUE)
  st <- make_ancombc_supp_table(res, gp, "SampleTypeTongue", "SampleType", "Tongue", "Tongue vs Feces",
                                "ASV", reference_level = "Feces")
  expect_true("prevalence_Tongue_pct" %in% colnames(st))
  r2 <- data.frame(taxon = c("A", "B", "C"),
                   lfc_GroupB = c(1.2, -0.8, 0.1), lfc_GroupC = c(0.5, -1.1, 0.3),
                   diff_GroupB = c(TRUE, TRUE, FALSE), diff_GroupC = c(FALSE, TRUE, FALSE),
                   diff_robust_GroupB = c(TRUE, FALSE, FALSE), diff_robust_GroupC = c(FALSE, TRUE, FALSE))
  built(abc2_plot(list(res = r2, res_pair = r2), var = "Group", method = "primary"))
})

test_that("preprocessing", {
  out <- capture.output(cl <- tax_clean(gp))
  tt <- as.matrix(tax_table(cl))
  expect_equal(colnames(tt), c("Kingdom", "Phylum", "Class", "Order", "Family", "Genus", "Species"))
  expect_true(any(grepl("_g$", tt[, "Species"])))
  f <- quiet(filter_phyloseq_custom(gp, 1e-4, 0.5))
  expect_lt(ntaxa(f$ps.filt), ntaxa(gp))
  expect_equal(nrow(summarize_phy(gp)), 1)
  s <- summarize_phy(gp, group = "SampleType")
  expect_equal(nrow(s), 3)
  expect_equal(colnames(s)[1], "SampleType")
  expect_equal(nrow(get_abundance_prevalence(gp)), ntaxa(gp))
  ff <- tempfile(fileext = ".fas"); seq_to_fas(c("ACGT", "GGCC"), ff)
  expect_true(file.exists(ff))
})

test_that("utils", {
  expect_true(1 %!in% 2:3)
  expect_equal(format_pval(0.0001), "<0.001")
  expect_match(format_mean_sd(0.1, 0.02), "^10\\.0 .* 2\\.0$")
  expect_s3_class(theme_soyeon(), "theme")
})
