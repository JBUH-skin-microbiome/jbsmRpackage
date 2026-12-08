# Function inventory (v0.2.0, 2026-12-08)

Functions are copied from the lab scripts. Duplicates were resolved by the lab (see section 3).
Code changes are marked in the source:
- `# [jbsm fix]` error or bug fix
- `# [jbsm change]` change requested by the lab (duplicate merge, new option)

## 1. Functions by category

### `R/preprocessing.R`
| Function | Source | Note |
|---|---|---|
| `tax_clean` | Swab 01_Preprocessing.Rmd | phyloseq in/out, `Genus_species`, empty ranks -> `X_k/_p/_c/_o/_f/_g` |
| `filter_phyloseq_custom` | CA | prevalence + mean relative abundance filter |
| `ps_tax_update` | FFM 260622 | ASV IDs, sequence, abundance into tax_table |
| `blast_arrange`, `seq_to_fas` | FFM 260622 | BLAST name split, FASTA writer |
| `get_abundance_prevalence` | Swab | abundance / prevalence per taxon |
| `summarize_asv_by_TC` | CA 0_Decontam.Rmd | TrueSample vs Ctrl summary |
| `summarize_phy` | Swab | **[change]** `group =` option (replaces `summarize_phyloseq_by_site`) |

### `R/alpha_diversity.R`
| Function | Source | Note |
|---|---|---|
| `create_alpha_diversity_df` | CA | `indices` argument, SampleID column |
| `alpha_plot` | CA alpha_plot + alpha_plot2, HS_microbiome_meta | **[change]** merged; `style = "hs"`(default, HS alpha_vertical) / `"violin"` / `"box"`; BH by default; brackets stacked automatically, KW label on top as `KW, p = 0.012 *`; `hide.ns = TRUE` by default (only significant pairs); `font_size` |
| `alpha_df` | CA (2026-07) | `indices`, NA handling, `p_adjust_method` |
| `calculate_rarefaction_curves` | Swab | |

### `R/beta_diversity.R`
| Function | Source | Note |
|---|---|---|
| `beta_plot` | FFM 260622 | **[change]** PERMANOVA + PERMDISP (ANOSIM removed), `covariates`, `strata`, `nperm = 9999`, `by`; `axis_style = "paper"` by default (no ticks/values, titles bottom-left; `"default"` = original axes); `font_size` for all text (stats label was ~5.7 pt) |
| `beta_plot.envfit` | FFM 260622 | envfit + PERMANOVA by terms (unchanged, still has ANOSIM) |
| `run_beta_stats`, `plot_pcoa`, `extract_envfit_vectors` | Swab | PCoA with taxa envfit arrows |
| `dendrogram_group_centroid` | Swab | |
| `phy_pairwisepermavnoa`, `pairwise_adonis_to_df` | CA / Swab | pairwise PERMANOVA (needs pairwiseAdonis) |

### `R/taxa_composition.R`
| Function | Source | Note |
|---|---|---|
| `Abund_cal` | Swab | returns the table (no CSV) |
| `Taxa_composition_table` | CA | "mean +/- SD %" table for papers |
| `make_abund_table` | CA | sample x taxon table (used by `Calculate_P_Values_sample_based`) |
| `taxa_plot` | FFM 260622 | **[change]** `palette = "original"`(default) / `"hs"` |
| `taxa_palettes`, `taxa_palette_colors` | new (HS_microbiome_meta colours) | named palettes: dark/light colour per phylum, gradient by number of taxa |
| `tax_plot.sp`, `sampleID_order`, `sampleID_order_g` | FFM 260622 | |

### `R/differential_abundance.R`
| Function | Source | Note |
|---|---|---|
| `mean_plot`, `mean_plot.sp` + `prepare_data`, `process_not_phylum`, `process_show_phylum`, `Mean_Abundance_Calculation`, `kruskal_wallis_test`, `wilcoxon_test`, `generate_mean_bar`, `generate_heatmap2`, `plot_p_values`, `log2fold_bar` | FFM 260622 | |
| `Calculate_P_Values_sample_based` | CA | |
| `volcano_plot`, `volcano_by_rank` | FFM 260622 | |
| `make_barplots_with_p`, `make_ancombc_supp_table` | Swab | ANCOM-BC2 |
| `abc2_plot` (`R/ancombc2_plot.R`, `R/abc2_helpers.R`) | jbsm | ANCOM-BC2 |

### `R/utils.R`
`%!in%`, `format_pval`, `format_mean_sd`, `theme_soyeon`, `save_ggplot_to_pptx`, `make_pptx`, `write_session_info`

## 2. Fixes (`[jbsm fix]`)
| Function | Problem |
|---|---|
| `create_alpha_diversity_df` | Sample names starting with a digit or containing `-` gave all-NA rows |
| `kruskal_wallis_test`, `wilcoxon_test` (in `mean_plot`) | Rows merged into `Others` were counted as replicates (p far too small); now one value per sample |
| `mean_plot.sp` | Called non-existent `generate_heatmap()` with >2 groups; `"_other"` vs `"_Other"` |
| `volcano_plot` | Checked `compar1` twice (message only) |
| `extract_envfit_vectors` | Error when taxa are rows; BH adjusted only among p < 0.05 |
| `dendrogram_group_centroid` | Error when taxa are rows; `Site2` hard-coded |
| `plot_pcoa` | Error without a `Skin.type` column |
| `make_ancombc_supp_table` | Called undefined `calculate_prevalence()` (added) |
| `Calculate_P_Values_sample_based` | Comparison labels did not match p-values with >= 3 groups |
| `phy_pairwisepermavnoa` | `pairwiseAdonis::` prefix + install message |
| `abc2_plot` | `guide = FALSE` -> `"none"` (ggplot2 3.5) |
| all | `library()` / `require()` removed (package dependencies in DESCRIPTION) |

## 3. Removed (lab decision, 2026-12-08)
| Removed | Kept instead |
|---|---|
| `alpha_plot` (FFM, Swab), `alpha_plot2` | merged `alpha_plot` |
| `alpha_df` (FFM), `alpha_stat` | `alpha_df` (CA) |
| `create_alpha_diversity_df` (FFM) | CA version |
| `beta_plot` (CA, Swab) | `beta_plot` (FFM + options) |
| `Abund_cal` (FFM, CSV writer) | `Abund_cal` (Swab) |
| `tax_clean` (FFM DADA2 template) | `tax_clean` (Swab) |
| `prevalence_filt`, `filter_phyloseq_by_prevalence_abundance` | `filter_phyloseq_custom` |
| `save_ggplot_to_pptx2`, `save_gg_pptx` | `save_ggplot_to_pptx` |
| `fig_theme` | `theme_soyeon` |
| `summarize_phyloseq_by_site` | `summarize_phy(group = )` |
| `summarize_asv_by_TC` (Swab), `get_abundance_prevalence` (CA) | CA / Swab versions above |
| All MockITS functions | (project-specific) |

Not included (project-specific): CA network / PICRUSt2 / old ANCOM / Supplementary helpers, Swab manuscript Rmd versions, FFM Cutadapt/DADA2 pipeline functions.
