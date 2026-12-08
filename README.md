# jbsmRpackage
JBUH Skin Microbiome Lab common R functions (phyloseq based).

## Install
```r
install.packages("devtools")
devtools::install_github("JBUH-skin-microbiome/jbsmRpackage", build_vignettes = TRUE)
library(jbsmRpackage)
vignette("jbsmRpackage")   # 예제 (phyloseq GlobalPatterns)
```

Functions are collected from the lab analysis scripts (KitHubb/Functions_for_Microbiome 260622,
CA_HV_reseq_R, Swab_comparison, HS_microbiome_meta) and grouped by category in `R/`.
Changes are marked `# [jbsm fix]` (error/bug fix) or `# [jbsm change]` (lab-requested change).

- 함수 출처와 수정 내역: `docs/function_inventory.md`
- 함수 추가·수정 규칙: `AGENTS.md`
- 각 함수 도움말: `?함수이름` (예: `?alpha_plot`)

## Functions (54)

### 1. 전처리 — `R/preprocessing.R`
| 함수 | 설명 |
|---|---|
| `tax_clean(ps)` | 빈 계급을 상위 계급 이름 + 접미사(`_k/_p/_c/_o/_f/_g`)로 채움, Species는 `Genus_Species` (phyloseq 입력/출력) |
| `filter_phyloseq_custom(ps, abundance_threshold, prevalence_threshold)` | prevalence와 평균 상대 풍부도를 둘 다 만족하는 taxa만 남김 (`$ps.filt`) |
| `ps_tax_update(ps)` | ASV ID, 서열, 길이, abundance를 tax_table에 추가 |
| `blast_arrange()` | BLAST 결과의 학명을 Genus / Species로 분리 |
| `seq_to_fas()` | 서열을 FASTA 파일로 저장 |
| `get_abundance_prevalence(ps)` | taxon별 총 read 수와 검출 샘플 수 |
| `summarize_asv_by_TC()` | 실제 샘플(TrueSample) vs 음성대조군(Ctrl) ASV 요약 (decontam 검토용) |
| `summarize_phy(ps, group = NULL)` | read 수, ASV·문·속·종 개수 요약 (`group`을 주면 그룹별) |

### 2. 알파 다양성 — `R/alpha_diversity.R`
| 함수 | 설명 |
|---|---|
| `create_alpha_diversity_df(ps, indices)` | 알파 다양성 지수 + 메타데이터 표 |
| `alpha_plot(table, x_, y_)` | 알파 다양성 그림. `style = "hs"`(기본) / `"violin"` / `"box"`, 쌍별 Wilcoxon(BH), 유의한 쌍만 표시(`hide.ns = TRUE`), 맨 위 `KW, p = 0.012 *`, `font_size` |
| `alpha_df(df, group, indices)` | 그룹별 평균·SD·CI, Kruskal-Wallis, 쌍별 Wilcoxon 표 |
| `calculate_rarefaction_curves(ps, measures, depths)` | rarefaction curve 데이터 |

### 3. 베타 다양성 — `R/beta_diversity.R`
| 함수 | 설명 |
|---|---|
| `beta_plot(ps, type, type_col, indices)` | PCoA + PERMANOVA + PERMDISP. `covariates`, `strata`, `nperm = 9999`, `by`, `axis_style = "paper"`(기본, 축 눈금 없음) / `"default"`, `font_size` |
| `beta_plot.envfit()` | PCoA + 변수 envfit 화살표 + 항목별 PERMANOVA |
| `run_beta_stats()` | 한 거리 지수에 대한 PERMANOVA |
| `plot_pcoa()` | Bray PCoA + 유의한 taxa envfit 화살표 |
| `extract_envfit_vectors()` | PCoA 축과 연관된 taxa 벡터 표 |
| `dendrogram_group_centroid(ps, group_var)` | 그룹 중심 간 거리 덴드로그램 |
| `phy_pairwisepermavnoa()` | 여러 거리 지수의 쌍별 PERMANOVA (pairwiseAdonis 필요) |
| `pairwise_adonis_to_df()` | pairwiseAdonis 결과를 표로 정리 |

### 4. 조성 — `R/taxa_composition.R`
| 함수 | 설명 |
|---|---|
| `taxa_plot(melt, taxa, tax_otu, x_axis)` | 문(phylum)별 색 계열의 상대 풍부도 누적 막대그래프. `palette = "original"`(기본) / `"hs"`, `phylum_or`로 샘플 정렬 |
| `tax_plot.sp()` | 종(Species) 수준 누적 막대그래프 |
| `sampleID_order()`, `sampleID_order_g()` | 특정 문 / 속 풍부도 순으로 샘플 정렬 |
| `taxa_palettes` | 이름 붙은 taxa 색 팔레트 목록 (문별 진한색·연한색) |
| `taxa_palette_colors()` | 팔레트에서 taxa 수에 맞춰 그라데이션 색 생성 |
| `Abund_cal(ps.glom, tax_level, group)` | taxon·그룹별 평균, SD, SE, 95% CI 표 |
| `Taxa_composition_table(ps, tax_level, group, cutoff)` | 논문용 "평균 ± SD %" 조성 표 |
| `make_abund_table()` | 샘플 × taxon 풍부도 표 |

### 5. 차등 풍부도 — `R/differential_abundance.R`, `R/ancombc2_plot.R`
| 함수 | 설명 |
|---|---|
| `mean_plot(melt, tax_level, tax_otu, type, palet)` | 평균 풍부도 막대(± SE) + LFC(2그룹) 또는 히트맵(3그룹 이상) + p / q |
| `mean_plot.sp()` | 종 수준 `mean_plot` |
| `prepare_data()`, `process_not_phylum()`, `process_show_phylum()`, `Mean_Abundance_Calculation()` | `mean_plot` 단계별 데이터 처리 |
| `kruskal_wallis_test()`, `wilcoxon_test()` | taxon별 그룹 간 검정 (샘플 단위) |
| `generate_mean_bar()`, `generate_heatmap2()`, `plot_p_values()`, `log2fold_bar()` | `mean_plot` 구성 그림 |
| `Calculate_P_Values_sample_based(ps, tax_level, group_column)` | taxon별 KW + 쌍별 Wilcoxon(BH) 표 |
| `volcano_plot()` | Wilcoxon volcano plot (구버전) |
| `volcano_by_rank(ps, rank, group_col, g1, g2)` | 계급별 volcano plot, 상위 N개 라벨, 결과표 |
| `abc2_plot(data, var, method)` | ANCOM-BC2 결과 히트맵 / LFC 그림 |
| `make_barplots_with_p(res, prefix)` | ANCOM-BC2 LFC 막대그래프 + q-value |
| `make_ancombc_supp_table()` | ANCOM-BC2 보충자료 표 (그룹별 prevalence 포함) |

### 6. 유틸 · 저장 — `R/utils.R`
| 함수 | 설명 |
|---|---|
| `%!in%` | `%in%`의 반대 |
| `format_pval()` | p-value 표기 (`<0.001` 등) |
| `format_mean_sd()` | "평균 ± SD" 문자열 |
| `theme_soyeon()` | 연구실 ggplot 테마 |
| `save_ggplot_to_pptx(ggplot_object, path, filename)` | ggplot을 편집 가능한 pptx로 저장 |
| `make_pptx()` | 빈 pptx 파일 생성 |
| `write_session_info()` | `sessionInfo()`를 txt로 저장 |

## Tutorial and Guide
Only for lab members
- KOR: https://www.notion.so/wait-a-minute/Protocol-Lab-packages-KOR-2e627c45489880479f86ddbae3d51403?source=copy_link
- ENG: https://www.notion.so/wait-a-minute/Protocol-Lab-packages-ENG-2e627c45489880b0b61bdcc26506aa30?source=copy_link
