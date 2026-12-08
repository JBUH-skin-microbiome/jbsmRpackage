# Functions are kept as in the original scripts.
#   [jbsm fix]    = error / bug fix (approved)
#   [jbsm change] = change requested by the lab (duplicate merge, new option)
# Source of each function is noted in its roxygen header.

# Source: Swab_comparison Script/functions.R
#' Mean/SD/SE/95% CI of abundance per taxon and group
#'
#' Original: Swab_comparison Script/functions.R
#' @param ps.glom See original script.
#' @param tax_level See original script.
#' @param group See original script.
#' @param path See original script.
#' @export
Abund_cal <- function(ps.glom, tax_level, group, path) {
  
  # melt
  melt <- psmelt(ps.glom)
  
  # setting
  Taxonomy <- as.vector(unique(melt[, tax_level]))
  meta <- data.frame(sample_data(ps.glom))
  meta_com <- meta[, group, drop = TRUE] %>% unique
  tax_num <- length(Taxonomy)
  
  # reset
  Total_result <- NULL
  
  ## Total abundance calculation
  Total_result <- melt %>%
    dplyr::group_by(!!rlang::sym(tax_level)) %>%
    dplyr::summarize(
      Total.Mean = mean(Abundance), # 평균
      Total.N    = n(),             # 행 개수
      Total.Sd   = sd(Abundance)    # 표준편차
    )
  
  ## Each group abundance calculation
  for (com in meta_com) {
    # 각 그룹별 계산
    melt.2 <- melt %>% filter(!!rlang::sym(group) == com)
    result <- melt.2 %>%
      dplyr::group_by(!!rlang::sym(tax_level)) %>%
      dplyr::summarize(
        !!paste0(com, ".Mean") := mean(Abundance),  # 평균
        !!paste0(com, ".N")    := n(),              # 행 개수
        !!paste0(com, ".Sd")  := sd(Abundance)      # 표준편차
      ) %>%   
      dplyr::mutate(!!paste0(com, ".se")      := !!rlang::sym(paste0(com, ".Sd"))    / sqrt(!!rlang::sym(paste0(com, ".N"))),           # 표준오차
                    !!paste0(com, ".lower")   := !!rlang::sym(paste0(com, ".Mean"))  - qnorm(0.975) * !!rlang::sym(paste0(com, ".se")), # 95% 신뢰 구간 하한
                    !!paste0(com, ".upper")   := !!rlang::sym(paste0(com, ".Mean"))  + qnorm(0.975) * !!rlang::sym(paste0(com, ".se")), # 95% 신뢰 구간 상한
                    !!paste0(com, ".CI95per") := !!rlang::sym(paste0(com, ".upper")) - !!rlang::sym(paste0(com, ".lower"))              # 95% 신뢰 구간
      )
    
    # abundance 결과 합치기
    Total_result <- bind_cols(Total_result, result[, -1])
  }
  return(Total_result)
}

#' Mean +/- SD composition table
#'
#' Original: ca_functions.R (see file header for source repository).
#' @param ps See original script.
#' @param tax_level See original script.
#' @param group See original script.
#' @param cutoff See original script.
#' @export
Taxa_composition_table <- function(ps, tax_level, group, cutoff = 0.01) {
  
  ps.glom <- phyloseq::tax_glom(ps, taxrank = tax_level)
  
  meta <- data.frame(phyloseq::sample_data(ps.glom))
  group_levels <- unique(as.character(meta[[group]]))
  
  df <- phyloseq::psmelt(ps.glom) %>%
    dplyr::group_by(Sample, .data[[group]], .data[[tax_level]]) %>%
    dplyr::summarise(
      Abundance = sum(Abundance),
      .groups = "drop"
    )
  
  total_stat <- df %>%
    dplyr::group_by(.data[[tax_level]]) %>%
    dplyr::summarise(
      Group = "Total",
      Mean  = mean(Abundance),
      Sd    = stats::sd(Abundance),
      .groups = "drop"
    )
  
  group_stat <- df %>%
    dplyr::group_by(.data[[tax_level]], .data[[group]]) %>%
    dplyr::summarise(
      Mean = mean(Abundance),
      Sd   = stats::sd(Abundance),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      Group = as.character(.data[[group]])
    ) %>%
    dplyr::select(
      dplyr::all_of(tax_level),
      Group,
      Mean,
      Sd
    )
  
  stat_long <- dplyr::bind_rows(total_stat, group_stat) %>%
    dplyr::mutate(
      Group = factor(Group, levels = c("Total", group_levels)),
      Value = paste0(
        sprintf("%.1f", Mean * 100),
        " ± ",
        sprintf("%.1f", Sd * 100)
      )
    )
  
  stat_wide <- stat_long %>%
    dplyr::select(
      dplyr::all_of(tax_level),
      Group,
      Value
    ) %>%
    tidyr::pivot_wider(
      names_from  = Group,
      values_from = Value,
      names_glue  = "{Group} (%)"
    )
  
  result <- total_stat %>%
    dplyr::filter(Mean > cutoff) %>%
    dplyr::arrange(dplyr::desc(Mean)) %>%
    dplyr::select(dplyr::all_of(tax_level)) %>%
    dplyr::left_join(stat_wide, by = tax_level)
  
  return(result)
}

#' Sample x taxon abundance table
#'
#' Original: ca_functions.R (see file header for source repository).
#' @param ps See original script.
#' @param tax_level See original script.
#' @param group See original script.
#' @export
make_abund_table <- function(ps, tax_level, group){
  df <- psmelt(ps)
  
  df_summary <- df %>% 
    dplyr::group_by(Sample, !!sym(group), !!sym(tax_level)) %>% 
    dplyr::summarise(Abund = sum(Abundance), .groups = "drop") %>%
    tidyr::pivot_wider(
      names_from = !!sym(tax_level),
      values_from = Abund,
      values_fill = 0
    )
  
  return(df_summary)
}

#' Stacked relative abundance bar plot grouped by phylum
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param melt See original script.
#' @param taxa See original script.
#' @param tax_otu See original script.
#' @param x_axis See original script.
#' @param phylum_or See original script.
#' @param palette "original" (default) or a palette name in [taxa_palettes], e.g. "hs".
#' @export
taxa_plot <- function(melt, taxa, tax_otu, x_axis, phylum_or = NULL,
                      palette = "original"){ # 2024 12 11
  # [jbsm change] palette = "original" (RColorBrewer per phylum, unchanged) or a name in taxa_palettes (e.g. "hs")
  
  #### Function ####
  
  F1.process_data = function(melt , taxa, tax_otu) {
    
    tax_tab <-   melt[, c("OTU", "Phylum", taxa)] %>% unique
    # tax_tab
    tax_tab2 <- tax_tab[tax_tab$OTU %in% tax_otu, ]
    tax_phylum <- tax_tab2$Phylum %>% unique
    tax_index <- tax_tab2[,  taxa,  drop=T]
    
    # Reconstruct taxa classified as Others
    melt.2 <- melt # Back up
    melt.2[!melt.2[, "Phylum"] %in% tax_phylum, "Phylum"] <- "Other"
    melt.2[!melt.2[, "Phylum"] %in% tax_phylum, taxa] <- "Other"
    
    
    # Genus 와 Phylum정렬
    if (taxa != "Species") {
      for (i in tax_phylum) {
        G <-tax_tab2[tax_tab2[, "Phylum"] == i, taxa]
        
        melt.2[melt.2[, "Phylum"] == i, taxa]
        
        
        
        melt.2[melt.2[, "Phylum"] == i & !melt.2[, taxa] %in% G, taxa] <- paste0(i, "_Other")
      }
      for (i in tax_phylum) {
        G <- tax_tab2[tax_tab2[, "Phylum"] == i, taxa]
        for (g in G) {
          melt.2[melt.2[, taxa] == g, taxa] <- paste0(i, "_", g)
        }
      }
    } else {
      for (i in tax_phylum) {
        G <- tax_tab2[tax_tab2[, "Phylum"] == i, taxa]
        melt.2[melt.2[, "Phylum"] == i & !melt.2[, taxa] %in% G, taxa] <- "Other"
        melt.2[melt.2[, "Phylum"] == i & !melt.2[, taxa] %in% G, "Phylum"] <- "Other"
      }
    }
    return(list(df = melt.2,
                Phylum_list = tax_phylum))
    
  }
  # F2.Order_data
  F2.Order_data = function(processed_data, Top_p, taxa){
    # phylum level 
    table <- processed_data[processed_data[, "Phylum" ] %in% Top_p, c("Abundance", "Phylum", taxa)]
    p_order <- table %>%  .[,"Phylum" ]%>% unique
    
    processed_data[,"Phylum"]  <- factor(processed_data[,"Phylum" ],  levels = c(sort(p_order), "Other"))
    
    # Genus order
    table_2 <- table %>% 
      dplyr::group_by(Phylum, !!rlang::sym(taxa)) %>%
      dplyr::summarise(sum.Abundance=sum(Abundance), .groups = 'drop') %>%
      dplyr::arrange( -sum.Abundance) %>%
      ungroup() %>% 
      as.data.frame()
    
    g_order <- table_2 %>% 
      dplyr::arrange(Phylum) %>%
      select(all_of(taxa))  %>% .[[1]]
    
    processed_data[ ,taxa] <- factor(processed_data[,taxa], levels = c(g_order, "Other"))
    return(list(df = processed_data, summary_df = table_2))
    
  }
  # get_palette_colors
  get_palette_colors = function(palette_name, num_taxa) {
    if (num_taxa == 1) {
      colors <- rev(brewer.pal(9, palette_name)[5])
    } else if (num_taxa == 2) {
      colors <- rev(brewer.pal(9, palette_name)[c(3, 7)])
    } else if (num_taxa >= 3 & num_taxa <= 9) {
      colors <- rev(brewer.pal(num_taxa, palette_name))
    } else {
      color_list <- rev(brewer.pal(9, palette_name))
      colors <- colorRampPalette(color_list)(num_taxa)
    }
    return(colors)
  } 
  # F3.generate_colors
  F3.generate_colors = function(df, taxa) {
    
    ## arrange by abundance and phylum
    table_3 <- df %>%
      dplyr::arrange(-sum.Abundance) %>%
      dplyr::arrange(Phylum) %>%
      dplyr::select(Phylum, !!rlang::sym(taxa))
    
    ## count taxa  (2024.09.24)
    categories <- table_3 %>% 
      dplyr::group_by(Phylum) %>% 
      dplyr::summarise(Taxa = n())
    colnames(categories)[2] <- taxa
    # categories <- aggregate(as.formula(paste(taxa, "Phylum", sep = "~")), 
    #                         table_3, 
    #                         function(x) length(unique(x))) 
    
    ## First phylum 
    # P_levels <- table_3$Phylum %>% unique
    
    ## color list 
    color_list.names <- categories[, "Phylum"]
    color_list <- vector("list", length(color_list.names))
    names(color_list) <- color_list.names
    
    ## 
    phylum_color_map <- list(
      # Bacteria
      Actinobacteria = "Reds",
      Actinobacteriota = "Reds",
      Actinomycetota = "Reds",
      
      Firmicutes = "Blues",
      Bacillota = "Blues",
      Firmicutes_A = "Blues",
      Firmicutes_B = "BuGn",
      Firmicutes_C = "PuBu",
      Firmicutes_D = "YlGnBu", 
      
      Bacteroidetes = "Purples",
      Bacteroidota = "Purples",
      
      Proteobacteria = "Greens",
      Pseudomonadota = "Greens",
      
      Fusobacteria = "YlOrBr",
      Fusobacteriota = "YlOrBr",
      
      # Fungi 
      Ascomycota = "RdPu",
      Basidiomycota = "YlOrBr"
      
      
      
      
      
    )
    
    basic_p <- names(phylum_color_map)
    other_colors <- c("BrBG", "Spectral", "BrBG", "PuOr"# "RdPu", "YlOrBr",
    )
    other_p <- categories$Phylum[!categories$Phylum %in% basic_p]
    In_p <- categories$Phylum[categories$Phylum %in% basic_p]
    
    phylum_color_map2 <- phylum_color_map[In_p]
    if (is.na(other_p[1])){
      phylum_color_map2 <- c(phylum_color_map2)
    } else {
      other_color_map <- setNames(other_colors[1:length(other_p)], other_p)
      phylum_color_map2 <- c(phylum_color_map2, other_color_map)  
      
    }
    
    for (phylum in names(phylum_color_map2)) {
      num_taxa <- categories[categories$Phylum == phylum, taxa]
      palette_name <- phylum_color_map2[[phylum]]
      
      if (length(num_taxa) > 0) {
        color_list[[phylum]] <- get_palette_colors(palette_name, as.numeric(num_taxa))
      }
    }
    
    
    color_vector <- unlist(color_list, use.names = FALSE)
    final_color <- c(color_vector, "#D3D3D3")
    return(final_color)
  }
  
  F5.taxa_plot <- function(df, color, taxa, x_axis){
    p <- ggplot(df, aes(x = !!rlang::sym(x_axis), y = Abundance, fill = !!rlang::sym(taxa))) +
      geom_bar(stat = "identity", position="fill") +
      labs(y = "Relative abundance") +
      theme_classic() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),  # x축 라벨 각도 조정
            plot.title = element_text(hjust = 0.5),  # 제목 가운데 정렬
            legend.position = "right",  # 범례를 하단에 위치
            legend.title = element_blank()) +  # 범례 제목 제거
      scale_fill_manual(values = color)   # 색상 팔레트 변경
    
    return(p)
  }
  
  
  

  F6.sampleID_order <- function(dff, phylum_or, x_axis) {
    sample_order <- dff %>% 
      dplyr::group_by(!!rlang::sym(x_axis)) %>% 
      data.frame() %>% 
      dplyr::mutate(Abundance = Abundance / sum(Abundance)) %>%
      dplyr::filter(Phylum %in% phylum_or) %>%  ########
      dplyr::group_by(!!rlang::sym(x_axis)) %>% 
      dplyr::summarise(Abundance = sum(Abundance)) %>% 
      dplyr::arrange(Abundance) %>%
      pull(!!rlang::sym(x_axis)) %>% as.character()
    
    dff[, x_axis] <- factor(dff[, x_axis], levels = sample_order)
    
    return(dff)
  }
  
  
  
  
  #### Run ####
  out2 <- F1.process_data(melt = melt, taxa = taxa, tax_otu = tax_otu)
  
  out3 <- F2.Order_data(processed_data = out2$df,
                        Top_p =  out2$Phylum_list, 
                        taxa = taxa)
  
  color_code <- if (identical(palette, "original")) {
    F3.generate_colors(df = out3$summary_df, 
                       taxa=taxa )
  } else {
    # [jbsm change] named colours from taxa_palettes
    taxa_palette_colors(out3$summary_df, taxa = taxa, palette = palette)
  }
  # return(list(out = out3$df, colors = color_code))  
  plot <- F5.taxa_plot(df = out3$df,
                       color = color_code, 
                       taxa = taxa, 
                       x_axis = x_axis)
  
  if (!is.null(phylum_or)){
    out4 <- out3
    out4$df <- F6.sampleID_order(df = out3$df, 
                                 phylum_or = phylum_or, 
                                 x_axis = x_axis)
    
    plot <- F5.taxa_plot(df = out4$df, 
                         color = color_code, 
                         taxa = taxa, 
                         x_axis = x_axis)
    
  } 
  return(out = list(plot = plot, 
                    data = out3,
                    color = color_code))
  
}

#' Species-level stacked bar plot
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param melt See original script.
#' @param taxa See original script.
#' @param tax_otu See original script.
#' @param x_axis See original script.
#' @param phylum_or See original script.
#' @export
tax_plot.sp <- function(melt, taxa, tax_otu, x_axis, phylum_or = NULL){ 
  # Tue Apr 22 10:49:40 2025 ------------------------------
  
  
  F1.Process_data <- function(melt, taxa, otu) {
    
    
    # pick taxa
    tax.summary <- melt[melt$OTU %in% otu, 
                        c("OTU", "Phylum", "Genus", "Species")] %>% unique
    
    tax_phylum  <- tax.summary$Phylum %>% unique
    tax_genus   <- tax.summary$Genus %>% unique
    tax_species <- tax.summary[,  taxa,  drop=T]
    
    ## 1. 일단 otu list에 없는 Phylum이나 Genus를 other로 치환 _________________
    melt.2 <- melt # Back up
    
    melt.2[!melt.2$Genus %in% tax_genus, "Genus"] <- "Other"
    melt.2[!melt.2$Genus %in% tax_genus, taxa] <- "Other"
    
    ## 2. Genus 들 중에 species level에서 otu list와 일치하지 않는 친구 -> Genus_other(Species 열에 추가)
    for (i in tax_genus) {
      G <-tax.summary[tax.summary[, "Genus"] == i, taxa]
      
      melt.2[melt.2[, "Genus"] == i & !melt.2[, taxa] %in% G, taxa] <- paste0(i, "_Other")
    }
    
    # check
    # melt.2$Species %>% unique
    
    ## 3.Phylum도 Genus list 에 없는 친구들 Other로 치환하기  __________________
    melt.2[!melt.2$Phylum %in% tax_phylum, "Phylum"] <- "Other"
    melt.2[!melt.2$Genus %in% tax_genus, "Phylum"] <- "Other"
    
    
    
    ## 4. 순서 지정하기 (chr to foctor)  _______________________________________
    tax.summary2 <- melt.2[, c("Phylum", "Genus", taxa)] %>% unique
    
    # Species level
    # [jbsm fix] label is "_Other" (capital O); was "_other"
    tax.summary3  <- tax.summary2 %>%
      dplyr::mutate( is_other = Species == paste0(Genus, "_Other")) %>%
      dplyr::arrange( Phylum, Genus, desc(is_other), Species) %>%
      dplyr::select(-is_other)  # 최종적으로는 is_other 컬럼 제거
    
    Species_order <- tax.summary3 %>% pull(Species)
    
    # Species level
    melt.3 <- melt.2
    melt.3[ ,taxa] <- factor(melt.3[,taxa], levels = c(Species_order))
    # melt.3[ ,taxa] %>% unique
    
    
    return(out = list(df=melt.3, tax_summary = tax.summary3) )
    
  }
  
  
  
  #############################################################################
  # get_palette_colors
  get_palette_colors  <- function(palette_name, num_taxa) {
    if (num_taxa == 1) {
      colors <- rev(brewer.pal(9, palette_name)[5])
    } else if (num_taxa == 2) {
      colors <- rev(brewer.pal(9, palette_name)[c(3, 7)])
    } else if (num_taxa >= 3 & num_taxa <= 9) {
      colors <- rev(brewer.pal(num_taxa, palette_name))
    } else {
      color_list <- rev(brewer.pal(9, palette_name))
      colors <- colorRampPalette(color_list)(num_taxa)
    }
    return(colors)
  }
  
  
  # F3.generate_colors
  F2.generate_colors = function(tax_summary, taxa) {
    ## count taxa  (2024.09.24)
    categories <- tax_summary[!tax_summary$Phylum %in%"Other", ] %>%
      group_by(Phylum) %>%
      summarise(Taxa = n())
    colnames(categories)[2] <- taxa
    
    ## color list
    color_list.names <- categories[["Phylum"]]
    color_list <- vector("list", length(color_list.names))
    names(color_list) <- color_list.names
    ##
    phylum_color_map <- list(
      # Bacteria
      Actinobacteria = "Reds", Actinobacteriota = "Reds", Actinomycetota = "Reds", 
      Firmicutes = "Blues", Bacillota = "Blues", Firmicutes_A = "Blues", 
      Firmicutes_B = "BuGn", Firmicutes_C = "PuBu", Firmicutes_D = "YlGnBu", 
      Bacteroidetes = "Purples", Bacteroidota = "Purples", Proteobacteria = "Greens", 
      Pseudomonadota = "Greens", Fusobacteria = "YlOrBr", Fusobacteriota = "YlOrBr",
      # Fungi
      Ascomycota = "RdPu",  Basidiomycota = "YlOrBr"
    )
    
    basic_p <- names(phylum_color_map)
    other_colors <- c("BrBG", "Spectral", "BrBG", "PuOr", "RdPu", "YlOrBr")
    other_p <- categories$Phylum[!categories$Phylum %in% basic_p]
    In_p <- categories$Phylum[categories$Phylum %in% basic_p]
    
    phylum_color_map2 <- phylum_color_map[In_p]
    if (is.na(other_p[1])){
      phylum_color_map2 <- c(phylum_color_map2)
    } else {
      other_color_map <- setNames(other_colors[1:length(other_p)], other_p)
      phylum_color_map2 <- c(phylum_color_map2, other_color_map)
      
    }
    
    for (phylum in names(phylum_color_map2)) {
      num_taxa <- categories[categories$Phylum == phylum, taxa]
      palette_name <- phylum_color_map2[[phylum]]
      
      if (length(num_taxa) > 0) {
        color_list[[phylum]] <- get_palette_colors(palette_name, as.numeric(num_taxa))
      }
    }
    
    
    color_vector <- unlist(color_list, use.names = FALSE)
    final_color <- c(color_vector, "#D3D3D3")
    return(final_color)
  }
  
  ##############################################################################
  F3.taxa_plot <- function(df, color, taxa, x_axis){
    p <- ggplot(df, aes(x = !!rlang::sym(x_axis), y = Abundance, fill = !!rlang::sym(taxa))) +
      geom_bar(stat = "identity", position="fill") +
      labs(y = "Relative Abundance") +
      theme_classic() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),  # x축 라벨 각도 조정
            plot.title = element_text(hjust = 0.5),  # 제목 가운데 정렬
            legend.position = "right",  # 범례를 하단에 위치
            legend.title = element_blank()) +  # 범례 제목 제거
      scale_fill_manual(values = color)   # 색상 팔레트 변경
    
    print(p)
  }
  
  sampleID_order <- function(df, phylum) {
    sample_order <- df%>%
      data.frame() %>%
      dplyr::group_by(!!rlang::sym(x_axis)) %>%
      mutate(Abundance = Abundance / sum(Abundance)) %>%
      filter(Phylum == phylum_or) %>%
      dplyr::group_by(!!rlang::sym(x_axis)) %>%
      dplyr::summarise(Abundance = sum(Abundance)) %>%
      dplyr::arrange(Abundance) %>%
      pull(!!rlang::sym(x_axis)) %>% as.character()
    
    df[, x_axis] <- factor(df[, x_axis], levels = sample_order)
    
    return(df)
  }
  
  #### Run ####
  out <- F1.Process_data(melt = melt, taxa = taxa, otu = tax_otu)
  
  color_code <- F2.generate_colors(tax_summary = out$tax_summary, taxa = taxa)
  
  plot <- F3.taxa_plot(out$df, color_code, taxa, x_axis)
  
  
  return(out = list(plot = plot,
                    data = out,
                    color = color_code))
  
  
}

#' Order samples by abundance of a phylum
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param tax_data See original script.
#' @param ph See original script.
#' @export
sampleID_order <- function(tax_data, ph) {
  sample_order <-  tax_data$data %>% 
    data.frame() %>%
    dplyr::group_by(SampleID) %>% 
    mutate(Abundance = Abundance / sum(Abundance)) %>%
    filter(Phylum == ph) %>% 
    dplyr::group_by(SampleID) %>% 
    dplyr::summarise(Abundance = sum(Abundance)) %>% 
    dplyr::arrange(Abundance) %>%
    pull(SampleID) %>% as.character()
  
  tax_data$data$SampleID <- factor(tax_data$data$SampleID, levels = sample_order)
  
  return(tax_data)
}

#' Order samples by abundance of a genus
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param tax_data See original script.
#' @param gn See original script.
#' @export
sampleID_order_g <- function(tax_data, gn = NULL) {
  sample_order <- tax_data$data %>% 
    data.frame() %>%
    dplyr::group_by(SampleID) %>% 
    mutate(Abundance = Abundance / sum(Abundance))
  sample_order <- sample_order %>%
    filter(Genus == gn) %>%
    dplyr::group_by(SampleID) %>%
    dplyr::summarise(Abundance = sum(Abundance)) %>%
    dplyr::arrange(Abundance) %>%
    pull(SampleID) %>% as.character()
  
  tax_data$data$SampleID <- factor(tax_data$data$SampleID, levels = sample_order)
  
  return(tax_data)
}


# [jbsm change] Named taxa palettes ------------------------------------------------
#' Named colour palettes for taxa bar plots
#'
#' Each phylum has a dark (first) and light (second) colour; taxa within a phylum get
#' a gradient between them according to their number. `"hs"` follows
#' KitHubb/HS_microbiome_meta (genus_colors). Phyla not listed get
#' `hcl.colors(, "Dark 3")` gradients; `Phylum_Other` gets a pale tint and `Other` grey.
#' Add a new palette by adding a list element.
#' @format Named list of palettes; each palette is a list with `phyla` (named list of
#'   c(dark, light)), `other` and `phylum_other_mix`.
#' @export
taxa_palettes <- list(
  hs = list(
    phyla = list(
      Actinobacteria = c("#00826C", "#9ECCC0"), Actinobacteriota = c("#00826C", "#9ECCC0"),
      Actinomycetota = c("#00826C", "#9ECCC0"),
      Firmicutes = c("#00506B", "#AFDEF6"), Bacillota = c("#00506B", "#AFDEF6"),
      Firmicutes_A = c("#00506B", "#AFDEF6"),
      Proteobacteria = c("#494999", "#C9C3E6"), Pseudomonadota = c("#494999", "#C9C3E6"),
      Bacteroidetes = c("#A41A68", "#F5D3E6"), Bacteroidota = c("#A41A68", "#F5D3E6"),
      Fusobacteria = c("#8C5A00", "#E8C98A"), Fusobacteriota = c("#8C5A00", "#E8C98A")
    ),
    other = "#D9DDE0",
    phylum_other_mix = 0.6
  )
)

#' Colours for taxa_plot() from a named palette
#'
#' @param summary_df `taxa_plot()` summary table (columns Phylum, taxon, sum.Abundance).
#' @param taxa Taxon column name.
#' @param palette Name in [taxa_palettes].
#' @return Named colour vector (names = taxa labels, plus "Other").
#' @export
taxa_palette_colors <- function(summary_df, taxa, palette = "hs") {
  if (!palette %in% names(taxa_palettes)) {
    stop("Unknown palette '", palette, "'. Available: original, ", paste(names(taxa_palettes), collapse = ", "))
  }
  pal <- taxa_palettes[[palette]]
  tab <- summary_df %>%
    dplyr::arrange(-sum.Abundance) %>%
    dplyr::arrange(Phylum) %>%
    dplyr::select(Phylum, !!rlang::sym(taxa))
  phyla <- unique(as.character(tab$Phylum))
  unknown <- setdiff(phyla, names(pal$phyla))
  extra <- if (length(unknown)) grDevices::hcl.colors(length(unknown), "Dark 3") else character()
  names(extra) <- unknown
  out <- character()
  for (ph in phyla) {
    lab <- as.character(tab[[taxa]][tab$Phylum == ph])
    ends <- if (ph %in% names(pal$phyla)) pal$phyla[[ph]] else
      c(extra[[ph]], grDevices::colorRampPalette(c(extra[[ph]], "#FFFFFF"))(10)[7])
    is_other <- grepl("_Other$", lab)
    cols <- character(length(lab))
    n_main <- sum(!is_other)
    if (n_main > 0) cols[!is_other] <- grDevices::colorRampPalette(ends)(n_main)
    if (any(is_other)) {
      cols[is_other] <- grDevices::colorRampPalette(c(ends[2], "#FFFFFF"))(11)[round(pal$phylum_other_mix * 10) + 1]
    }
    out <- c(out, stats::setNames(cols, lab))
  }
  c(out, Other = pal$other)
}
