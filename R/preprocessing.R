# Functions are kept as in the original scripts.
#   [jbsm fix]    = error / bug fix (approved)
#   [jbsm change] = change requested by the lab (duplicate merge, new option)
# Source of each function is noted in its roxygen header.

# Source: Swab_comparison 01_Preprocessing.Rmd
#' Fill empty ranks of a phyloseq tax_table (Kingdom_k ... Genus_g)
#'
#' Original: Swab_comparison 01_Preprocessing.Rmd
#' @param ps See original script.
#' @export
tax_clean <- function(ps) {
  table <- data.frame(tax_table(ps))
  tax <- table[,c("Kingdom", "Phylum", "Class", "Order", "Family", "Genus", "Species")]
  tax
  
  # 2) NA -> ""
  tax[is.na(tax)] <- ""
  tax[tax=="__"] <- ""
  tax[tax=="NA"] <- ""
  tax[tax=="uncultured"] <- ""
  
  # 3) paste [Unclassified + NA] 
  tax_clean <- data.frame(tax)
  for (i in 1:nrow(tax_clean)){
    if (tax_clean[i,7] != ""){
      tax_clean$Species[i] <- paste0(tax_clean$Genus[i],"_", tax_clean$Species[i]) # database에 따라 다름 
      # tax_clean$Species[i] <- str_replace(tax_clean$Species[i], " ", "_")
    } else if (tax_clean[i,2] == ""){
      kingdom <- paste0(tax_clean[i,1],"_k")
      tax_clean[i, 2:7] <- kingdom
    } else if (tax_clean[i,3] == ""){
      phylum <- paste0( tax_clean[i,2],"_p")
      tax_clean[i, 3:7] <- phylum
    } else if (tax_clean[i,4] == ""){
      class <- paste0( tax_clean[i,3],"_c")
      tax_clean[i, 4:7] <- class
    } else if (tax_clean[i,5] == ""){
      order <- paste0( tax_clean[i,4],"_o")
      tax_clean[i, 5:7] <- order
    } else if (tax_clean[i,6] == ""){
      family <- paste0( tax_clean[i,5],"_f")
      tax_clean[i, 6:7] <- family
    } else if (tax_clean[i,7] == ""){
      tax_clean$Species[i] <- paste0(tax_clean$Genus[i],"_g")
    }
  }
  print(tax_clean)
  tax_table(ps) <- tax_table(as.matrix(tax_clean))
  return(ps)
}

# Source: CA_HV_reseq_R Script/Microbiome_Analysis_Functions.R
#' Prevalence and mean relative abundance filter
#'
#' Original: CA_HV_reseq_R Microbiome_Analysis_Functions.R
#' @param ps See original script.
#' @param abundance_threshold See original script.
#' @param prevalence_threshold See original script.
#' @export
filter_phyloseq_custom <- function(ps, abundance_threshold, prevalence_threshold){
  
  ps  <- prune_taxa(taxa_sums(ps)>0, ps)
  ps  <- prune_samples(sample_sums(ps)>0, ps)
  
  # 1. Prevalence filtering
  
  # OTU/ASV가 column에 있으면 row로 전환
  if (!taxa_are_rows(ps)) {
    otu_table(ps) <- t(otu_table(ps))
  }
  
  
  prevalence_table <- apply(X = otu_table(ps),
                            MARGIN = 1,
                            FUN = function(x){ sum(x > 0) })
  
  prevalence_df <- data.frame(Prevalence = prevalence_table,
                              TotalAbundance = taxa_sums(ps),
                              tax_table(ps))
  
  prevalence_cutoff <- prevalence_threshold * nsamples(ps)
  
  keep_by_prevalence <- rownames(prevalence_df)[prevalence_df$Prevalence >= prevalence_cutoff]
  ps_prevalent <- prune_taxa(keep_by_prevalence, ps)
  
  # 2. Abundance filtering (after converting to relative abundance)
  ps_rel <- transform_sample_counts(ps, function(x) x / sum(x))
  
  # Compute average abundance across all samples
  avg_abund <- taxa_sums(ps_rel) / nsamples(ps_rel)
  keep_by_abundance <- names(avg_abund[avg_abund >= abundance_threshold])
  
  
  both <- intersect(keep_by_abundance,keep_by_prevalence )
  
  
  ps_filtered <- prune_taxa(both, ps_prevalent)
  ps_filtered <- prune_samples(sample_sums(ps_filtered)>0, ps_filtered)
  
  return(out = list(
    ps.filt = ps_filtered,
    otu_list.pre = keep_by_prevalence, 
    otu_list.abun = keep_by_abundance,
    otu_list.both =both
  ))
}

#' Add ASV IDs, sequence, abundance to tax_table
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param physeq_obj See original script.
#' @export
ps_tax_update <- function(physeq_obj) {
  # Tue Apr  8 15:00:37 2025 ------------------------------
  
  
  # Extract taxonomy and sequence data
  tax_df <- tax_table(physeq_obj) %>% data.frame()
  seq_df <- refseq(physeq_obj) %>%
    as.data.frame() %>%
    dplyr::rename(Sequence = x) %>%
    mutate(length = str_length(Sequence))
  
  # Combine taxonomy and sequence information
  merged_df <- cbind(tax_df, seq_df)
  
  # Add abundance and relative abundance
  merged_df$Abundance <- taxa_sums(physeq_obj)
  merged_df$RelativeAbundance <- round(merged_df$Abundance * 100 / sum(merged_df$Abundance), 4)
  
  # Determine digit length based on number of taxa
  num_taxa <- ntaxa(physeq_obj)
  digit_length <- nchar(as.character(num_taxa))
  asv_format <- paste0("ASV_%0", digit_length, "d")
  
  # Sort and assign ASV IDs
  merged_df <- merged_df %>%
    arrange(-Abundance) %>%
    mutate(ASV = sprintf(asv_format, 1:nrow(.)))
  
  # Update tax_table in phyloseq object
  updated_physeq <- physeq_obj
  tax_table(updated_physeq) <- tax_table(as.matrix(merged_df))
  
  return(list(
    updated_phyloseq = updated_physeq,
    tax_table_df = tax_table(updated_physeq) %>% data.frame()
  ))
}

#' Split BLAST scientific names into Genus/Species
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param blast_output See original script.
#' @param ASV See original script.
#' @export
blast_arrange <- function( blast_output, ASV) {
  
  table <- data.frame(
    `ASV` = blast_output[, ASV],
    `Before` = blast_output$sscinames,
    `Genus`  = NA,
    `Species` = NA,
    `Genus_Species` = NA
  )
  
  
  Clear_Species <- function(data) {
    Sp <- strsplit(data, " ")[[1]]          # 문자열 분할
    Genus <- Sp[1]
    Species <- Sp[2]
    G_S   <- paste(Sp[1], Sp[2]) # , sep = " ") # 첫 번째 및 두 번째 단어 출력
    
    return(c(Genus, Species, G_S ))
  }
  
  for (i in blast_output$sscinames ) {
    table[table$Before == i, "Genus"] <- Clear_Species(i)[1]
    table[table$Before == i, "Species"] <-Clear_Species(i)[2]
    table[table$Before == i, "Genus_Species"] <- Clear_Species(i)[3]
  }
  return(table)
}

#' Write sequences to FASTA
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param seq See original script.
#' @param path See original script.
#' @export
seq_to_fas <- function(seq, path) {
  fas <- data.frame(
    ID = seq,
    Sequence =  seq)
  
  
  # save as fas
  Xfasta <- character(nrow(fas) * 2)
  Xfasta[c(TRUE, FALSE)] <- paste0(">", fas$ID)
  Xfasta[c(FALSE, TRUE)] <- fas$Sequence
  
  print(glue("save .fas file in ",path ))
  
  writeLines(Xfasta, path)
  
}

#' Total abundance and prevalence per taxon
#'
#' Original: swab_functions.R (see file header for source repository).
#' @param ps_obj See original script.
#' @export
get_abundance_prevalence <- function(ps_obj) {
  
  M <- otu_table(ps_obj) %>% 
    as.matrix()
  
  # taxa가 row에 있으면 sample × taxa 형태로 전치
  if (taxa_are_rows(ps_obj)) {
    M <- t(M)
  }
  
  M <- as.data.frame(M)
  M[M > 0] <- 1
  
  df <- data.frame(
    Abundance = taxa_sums(ps_obj),
    Prevalence = colSums(M)
  )
  
  return(df)
}

#' ASV abundance/prevalence in TrueSample vs Ctrl
#'
#' Original: ca_functions.R (see file header for source repository).
#' @param ps See original script.
#' @param group_var See original script.
#' @export
summarize_asv_by_TC <- function(ps, group_var = "T_C") {
  
  # 1) Relative abundance 변환
  ps.rel <- transform_sample_counts(ps, function(x) {
    if (sum(x) == 0) x else x / sum(x)
  })
  
  # 2) OTU table 정리: ASV x Sample 형태로 고정
  otu <- as(otu_table(ps.rel), "matrix")
  if (!taxa_are_rows(ps.rel)) otu <- t(otu)
  
  # 3) Metadata
  meta <- as.data.frame(sample_data(ps.rel))
  
  if (!group_var %in% colnames(meta)) {
    stop(paste0(group_var, " column is not found in sample_data(ps)."))
  }
  
  # 4) 그룹별 샘플 지정
  true_samples    <- rownames(meta)[meta[[group_var]] == "TrueSample"]
  control_samples <- rownames(meta)[meta[[group_var]] == "Ctrl"]
  
  # 5) 그룹별 matrix
  otu_true    <- otu[, true_samples, drop = FALSE]
  otu_control <- otu[, control_samples, drop = FALSE]
  
  # 6) Taxonomy table
  tax_df <- as.data.frame(tax_table(ps)) %>%
    rownames_to_column("ASV")
  
  # 7) ASV별 abundance / prevalence / prevalence percent
  asv_summary <- tibble(
    ASV = rownames(otu),
    
    Abundance.TrueSample = rowMeans(otu_true),
    Abundance.Control    = rowMeans(otu_control),
    
    Prevalence.TrueSample = rowSums(otu_true > 0),
    Prevalence.Control    = rowSums(otu_control > 0),
    
    PrevalencePercent.TrueSample = rowSums(otu_true > 0) / length(true_samples) * 100,
    PrevalencePercent.Control    = rowSums(otu_control > 0) / length(control_samples) * 100
  )
  
  # 8) Taxonomy와 결합
  asv_summary <- tax_df %>%
    left_join(asv_summary, by = "ASV")
  
  return(asv_summary)
}

#' Read and taxa count summary
#'
#' Original: swab_functions.R (see file header for source repository).
#' @param ps phyloseq object.
#' @param group Optional sample_data column; one row per level.
#' @param group_levels Optional subset/order of levels.
#' @export
summarize_phy <- function(ps, group = NULL, group_levels = NULL) {
  # [jbsm change] lab request: optional `group` -> one row per level (replaces summarize_phyloseq_by_site)
  if (!is.null(group)) {
    if (!group %in% colnames(sample_data(ps))) {
      stop("The specified group is not in the sample_data of the phyloseq object.")
    }
    vals <- as.character(sample_data(ps)[[group]])
    lv <- if (is.null(group_levels)) unique(vals) else group_levels
    out <- lapply(lv, function(l) {
      res <- summarize_phy(prune_samples(sample_names(ps)[vals == l], ps))
      tibble::add_column(res, !!group := l, .before = 1)
    })
    return(dplyr::bind_rows(out))
  }
  
  ps_sub <- prune_taxa(taxa_sums(ps) > 0, ps)
  
  # Read count
  reads <- sample_sums(ps_sub)
  mean_reads <- mean(reads)
  sd_reads <- sd(reads)
  
  # Taxonomic richness
  tax_table_df <- as.data.frame(tax_table(ps_sub))
  n_asv     <- ntaxa(ps_sub)
  n_phylum  <- n_distinct(na.omit(tax_table_df$Phylum))
  n_genus   <- n_distinct(na.omit(tax_table_df$Genus))
  n_species <- n_distinct(na.omit(tax_table_df$Species))
  
  # 결과 반환
  result_tbl  <- tibble(
    Total_reads = round(sum(reads), 1),
    Mean_Reads = round(mean_reads, 1),
    SD_Reads = round(sd_reads, 1),
    ASV_Count = n_asv,
    Phylum_Count = n_phylum,
    Genus_Count = n_genus,
    Species_Count = n_species)
  
  return(result_tbl)
}
