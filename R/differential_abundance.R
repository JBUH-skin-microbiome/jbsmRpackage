# Functions are kept as in the original scripts.
#   [jbsm fix]    = error / bug fix (approved)
#   [jbsm change] = change requested by the lab (duplicate merge, new option)
# Source of each function is noted in its roxygen header.

#' Mean abundance plot with LFC/heatmap and p-values
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param melt See original script.
#' @param tax_level See original script.
#' @param tax_otu See original script.
#' @param type See original script.
#' @param palet See original script.
#' @param Phylum See original script.
#' @export
mean_plot <- function(melt,
                      tax_level = "Genus",
                      tax_otu ,
                      type = "Group",
                      palet,
                      Phylum = c("Show")){
  
  # if(is.null(palet) ){ palet = c("red", "blue", "grey")}
  
  # 1. data melt
  out_data <- prepare_data(melt, tax_level, tax_otu )
  
  # 2. change label by Top N
  if (Phylum == "Not") {   
    out_data2 <- process_not_phylum(ps.mlt2 = out_data$melt,
                                    tax_level = tax_level, 
                                    Top_p = out_data$Top_p, 
                                    p_tax_table =  out_data$tax_table)
  } else if (Phylum == "Show" ){
    out_data2 <- process_show_phylum(ps.mlt2 = out_data$melt,
                                    tax_level = tax_level, 
                                    Top_p = out_data$Top_p, 
                                    p_tax_table =  out_data$tax_table)
  }
  
  
  # 3. Mean_Abundance_Calculation
  df <- Mean_Abundance_Calculation(out_data2, tax_level, type)
  type_num <- length(unique(df[,type]))
  print("step2")
  
  
  # 4.Graph Generation
  
  if(type_num>2){
    mean_bar <- generate_mean_bar(df = df, tax_level = tax_level, type = type, col = palet)
    kruskal_df <- kruskal_wallis_test(out_data2, type, tax_level)
    p_val_ano <- plot_p_values(df=kruskal_df, adj = "No") 
    p_adj_ano <- plot_p_values(df=kruskal_df, adj = "Yes")
    heatmap <- generate_heatmap2(melt2 = out_data2, tax_level = tax_level, type = type)
    statistical_result <- kruskal_df
    
    
  } else if(type_num==2){
    
    mean_bar <- generate_mean_bar(df = df, tax_level = tax_level, type = type, col = palet)
    logfold_bar <- log2fold_bar(df = df, tax_level = tax_level, col = palet)
    wilcoxon_df <- wilcoxon_test(data = out_data2, 
                                 type = type,
                                 tax_level = tax_level)
    p_val_ano <- plot_p_values(df = wilcoxon_df, adj = "No") 
    p_adj_ano <- plot_p_values(df = wilcoxon_df, adj = "Yes")
    statistical_result <- wilcoxon_df
    
  }
  
  
  # 5. Show plot
  
  # weights <- c(mean_bar = 1.5, logfold_bar = 0.7, p_val_ano = 0.5, p_adj_ano = 0.5, heatmap = 1.2)
  # selected_weights <- weights[names(selected_plots)]
  
  if(type_num>2){
    
    plot <- mean_bar + heatmap + p_val_ano + p_adj_ano +
      patchwork::plot_layout(ncol = 4, nrow = 1, widths = c(1.3, 0.4, 0.4,0.4)) # 1.5 -> 1.3 (26.03.27)
    
  } else if(type_num==2){
    plot <- mean_bar + logfold_bar + p_val_ano + p_adj_ano +
      patchwork::plot_layout(ncol = 4, nrow = 1, widths = c(1.3, 0.4, 0.4,0.4))
    
  }
  
  
  
  #   if (all(elements %in% c("mean_bar","p_val_ano", "p_adj_ano" ))){
  #     plot <- get(elements[1]) + get(elements[2]) + get(elements[3]) +
  #       patchwork::plot_layout(ncol = 3, nrow = 1, widths = c(1.3, 0.7, 0.5))
  #   } else if (all(elements %in% c("mean_bar","logfold_bar","p_adj_ano" ))){
  #     plot <- get(elements[1]) + get(elements[2]) + get(elements[3]) +
  #       patchwork::plot_layout(ncol = 3, nrow = 1, widths = c(1.3, 0.7, 0.5))
  #   } else if (all(elements %in% c("mean_bar","p_adj_ano" ))){    
  #     plot <- get(elements[1]) + get(elements[2]) +
  #       patchwork::plot_layout(ncol = 2, nrow = 1, widths = c(1.5,  0.5))
  #   } else if (all(elements %in% c("mean_bar","p_val_ano" ))){    
  #     plot <- get(elements[1]) + get(elements[2]) +
  #       patchwork::plot_layout(ncol = 2, nrow = 1, widths = c(1.5,  0.5))
  #   } else if (all(elements %in% c("mean_bar","logfold_bar","p_val_ano" ))){
  #     plot <- get(elements[1]) + get(elements[2]) + get(elements[3]) +
  #       patchwork::plot_layout(ncol = 3, nrow = 1, widths = c(1.3, 0.7, 0.5))
  #   } else if (all(elements %in% c("mean_bar", "logfold_bar" , "p_val_ano","p_adj_ano"))){
  #     plot <- mean_bar + logfold_bar + p_val_ano + p_adj_ano +
  #       patchwork::plot_layout(ncol = 4, nrow = 1, widths = c(1.5, 0.7, 0.4,0.4))
  #   }
  #   print(plot)
  
  
  out =  list(plot = plot, 
              statistical_result = statistical_result, 
              df=df )
  return(out)
  
}

#' mean_plot step 1: define Others
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param melt See original script.
#' @param tax_level See original script.
#' @param tax_otu See original script.
#' @export
prepare_data = function(melt, tax_level,  tax_otu) {
  
  # make taxonomy table 
  tax_tab <-   melt[, c("OTU", "Phylum", tax_level)] %>% unique
  
  # subset taxa by OTU ID
  tax_tab2 <- tax_tab[tax_tab$OTU %in% tax_otu, ]
  tax_phylum <- tax_tab2$Phylum %>% unique
  tax_index <- tax_tab2[,  tax_level,  drop=T]
  
  # Reconstruct taxa classified as Others
  melt.2 <- melt # Back up
  melt.2[!melt.2[, "Phylum"] %in% tax_phylum, "Phylum"] <- "Others"
  melt.2[!melt.2[, "Phylum"] %in% tax_phylum, tax_level] <- "Others"
  
  
  out=list(melt = melt.2,  tax_table=tax_tab2,  Top_p= tax_phylum,  Top_taxa=tax_index)
  return(out)
}

#' mean_plot step 2: labels without phylum
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param ps.mlt2 See original script.
#' @param tax_level See original script.
#' @param Top_p See original script.
#' @param p_tax_table See original script.
#' @export
process_not_phylum <- function(ps.mlt2, tax_level, Top_p, p_tax_table) {
  for (i in Top_p) {
    G <- p_tax_table[p_tax_table[, "Phylum"] == i, tax_level]
    ps.mlt2[ps.mlt2[, "Phylum"] == i & !ps.mlt2[, tax_level] %in% G, tax_level] <- "Others"
  }
  ps.mlt3 <- ps.mlt2
  table <- ps.mlt3[ps.mlt3[, "Phylum"] %in% Top_p, c("Abundance", tax_level)]
  table.2 <- table %>% group_by(!!rlang::sym(tax_level)) %>% dplyr::summarise(sum.Abundance = sum(Abundance), .groups = 'drop')
  g_order <- table.2 %>%
    dplyr::arrange(-sum.Abundance) %>%
    select(!!rlang::sym(tax_level))
  ps.mlt3[, tax_level] <- factor(ps.mlt3[, tax_level], levels = rev(c(g_order[g_order != "Others"], "Others")))
  return(ps.mlt3)
}

#' mean_plot step 2: labels with phylum prefix
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param ps.mlt2 See original script.
#' @param tax_level See original script.
#' @param Top_p See original script.
#' @param p_tax_table See original script.
#' @export
process_show_phylum <- function(ps.mlt2, tax_level, Top_p, p_tax_table) {
  for (i in Top_p) {
    G <- p_tax_table[p_tax_table[, "Phylum"] == i, tax_level]
    ps.mlt2[ps.mlt2[, "Phylum"] == i & !ps.mlt2[, tax_level] %in% G, tax_level] <- paste0(i, "_Others")
  }
  
  for (i in Top_p) {
    G <- p_tax_table[p_tax_table[, "Phylum"] == i, tax_level]
    for (g in G) {
      ps.mlt2[ps.mlt2[, tax_level] == g, tax_level] <- paste0(i, "_", g)
    }
  }
  
  ps.mlt3 <- ps.mlt2
  
  table <- ps.mlt3[ps.mlt3[, "Phylum"] %in% Top_p, c("Abundance", "Phylum", tax_level)]
  table.2 <- table %>% group_by(!!rlang::sym("Phylum"), !!rlang::sym(tax_level)) %>%
    dplyr::summarise(sum.Abundance = sum(Abundance), .groups = 'drop') %>%
    as.data.frame()
  
  table.2[grepl("_Other", table.2[, tax_level]), "Other_taxa"] <- TRUE
  
  g_order <- table.2 %>%
    dplyr::arrange(sum.Abundance) %>%
    dplyr::arrange(desc(-Other_taxa)) %>%
    # dplyr::arrange((!!rlang::sym(tax_level) == paste0(Phylum, "_Others"))) %>%
    dplyr::arrange(desc(Phylum)) %>% .[, tax_level]
  p_order <- table %>% .[, "Phylum"] %>% unique %>% sort
  
  ps.mlt3[, "Phylum"] <- factor(ps.mlt3[, "Phylum"], levels = rev(p_order))
  ps.mlt3[, tax_level] <- factor(ps.mlt3[, tax_level], levels = c("Others", g_order))
  return(ps.mlt3)
}

#' mean_plot step 3: mean abundance per group
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param ps.mlt3 See original script.
#' @param tax_level See original script.
#' @param type See original script.
#' @export
Mean_Abundance_Calculation <- function(ps.mlt3, tax_level, type){
  ps.mlt4 <-ps.mlt3 %>% 
    group_by(Sample, !!rlang::sym(tax_level), !!rlang::sym(type)) %>% 
    summarise(Abundance2 = sum(Abundance))
  
  df <- plyr::ddply(ps.mlt4, c(tax_level, type), 
                    dplyr::summarise, 
                    Mean=mean(Abundance2),
                    Sd=sd(Abundance2, na.rm=TRUE), 
                    N=length(Abundance2), 
                    Se=Sd/sqrt(N))
  return(df)
}

#' Kruskal-Wallis test per taxon
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param data See original script.
#' @param type See original script.
#' @param tax_level See original script.
#' @export
kruskal_wallis_test <- function(data, type, tax_level) {
  if ("Sample" %in% colnames(data)) {  # [jbsm fix] one value per sample (rows merged into "Others" were counted as replicates)
    data <- data %>%
      dplyr::group_by(Sample, !!rlang::sym(tax_level), !!rlang::sym(type)) %>%
      dplyr::summarise(Abundance = sum(Abundance), .groups = "drop") %>%
      as.data.frame()
  }
  
  kruskal_df <- data %>%
    tidyr::nest(data = -tax_level) %>%
    dplyr::mutate(
      test = purrr::map(.x = data, ~ kruskal.test(as.formula(glue("Abundance ~ {type}")), data = .x) %>% tidy))  %>%
    tidyr::unnest(test) %>%
    dplyr::mutate(p.adjust = p.adjust(p.value, method = "BH")) %>%
    select(!!rlang::sym(tax_level), p.value, p.adjust) %>%
    as.data.frame()
  
  # 추가적인 처리
  kruskal_df <- kruskal_df %>%
    dplyr::mutate(fil = "f") %>%
    dplyr::mutate(rank = as.numeric(rank(as.factor(kruskal_df[, tax_level]))))
  
  colnames(kruskal_df)[2:3] <- c("p.val", "p.adj")
  return(kruskal_df)
}

#' Wilcoxon test per taxon
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param data See original script.
#' @param type See original script.
#' @param tax_level See original script.
#' @export
wilcoxon_test <- function(data, type, tax_level) {
  if ("Sample" %in% colnames(data)) {  # [jbsm fix] one value per sample (rows merged into "Others" were counted as replicates)
    data <- data %>%
      dplyr::group_by(Sample, !!rlang::sym(tax_level), !!rlang::sym(type)) %>%
      dplyr::summarise(Abundance = sum(Abundance), .groups = "drop") %>%
      as.data.frame()
  }
  
  wilcox_df <- data %>%
    tidyr::nest(data = -tax_level) %>%
    dplyr::mutate(test = purrr::map(.x = data, ~ wilcox.test(as.formula(glue("Abundance ~ {type}")), data = .x) %>% tidy)) %>%
    tidyr::unnest(test) %>%
    dplyr::mutate(p.adjust = p.adjust(p.value, method = "BH")) %>%
    dplyr::select(!!rlang::sym(tax_level), p.value, p.adjust) %>%
    as.data.frame()
  
  wilcox_df <- wilcox_df %>%
    dplyr::mutate(fil = "f") %>%
    dplyr::mutate(rank = as.numeric(rank(as.factor(wilcox_df[, tax_level]))))
  
  colnames(wilcox_df)[2:3] <- c("p.val", "p.adj")
  
  return(wilcox_df)
}

#' Mean abundance bar plot
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param df See original script.
#' @param tax_level See original script.
#' @param type See original script.
#' @param col See original script.
#' @export
generate_mean_bar <- function(df, tax_level, type, col) {
  
  
  mean_bar <- ggplot(df,  aes(y = !!rlang::sym("Mean"), 
                              x = !!rlang::sym(tax_level), 
                              fill = !!rlang::sym(type)))  +
    # geom_bar(stat = "identity", position = "dodge") +
    geom_bar(stat = "identity",  position=position_dodge2(reverse = TRUE)) +
    scale_fill_manual(values = col) + 
    ggplot2::coord_flip()
  
  df
  mean_bar2 <- mean_bar +
    geom_errorbar(aes(ymin = Mean - Se, ymax = Mean + Se), 
                  position = position_dodge2(reverse = TRUE, padding = 0.5),
                  # width =1 
    ) +
    theme_classic() 
  mean_bar3 <- mean_bar2 +
    GGally::geom_stripped_cols() + 
    labs(y = "Relative abundance", x = NULL) + 
    theme(axis.ticks.y = element_blank(),
          axis.line.y = element_blank(),
          axis.line.x = element_line(linewidth  = 0.5),
          axis.ticks.x = element_line(linewidth  = 0.5),
          panel.grid.major.y = element_blank(),
          panel.grid.major.x = element_blank(),
          axis.text = element_text(size = 10, color = "black"),
          axis.text.x = element_text(margin = ggplot2::margin(r = 0)), 
          axis.text.y = element_text(size = 10, color = "black", margin = ggplot2::margin(b = 6), hjust = 0),
          axis.title.x = ggplot2::element_text(size = 10, color = "black", hjust = 0.5),
          legend.title = element_blank(),
          legend.position = "top",
          legend.key.size = ggplot2::unit(0.1, "cm"),
          legend.direction = "vertical",
          legend.justification = "left",
          legend.text = ggplot2::element_text(size = 8, face = "bold"),
          legend.box.just = "right", 
          plot.margin = ggplot2::margin(0, 0.5, 0.5, 0, unit = "cm")
    ) 
  print(mean_bar3)
}

#' Min-max scaled mean abundance heatmap
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param melt2 See original script.
#' @param tax_level See original script.
#' @param type See original script.
#' @export
generate_heatmap2 <- function(melt2, tax_level, type) {
  data <- melt2[, c("Sample", tax_level, "Abundance", type)] %>%
    dplyr::group_by(.data[["Sample"]], .data[[type]], .data[[tax_level]]) %>%
    dplyr::summarise(SampleAbundance = sum(Abundance), .groups = "drop") %>%
    dplyr::group_by(.data[[tax_level]], .data[[type]]) %>%
    dplyr::summarise(MeanAbundance = mean(SampleAbundance),
                     .groups = "drop")
  
  data2 <- data %>%
    dplyr::group_by(.data[[tax_level]]) %>%
    dplyr::mutate(MMS_Abundance =
                    (MeanAbundance - min(MeanAbundance)) /
                    (max(MeanAbundance) - min(MeanAbundance))) %>%
    dplyr::ungroup()
  
  heat <- ggplot2::ggplot(data2, ggplot2::aes(x = .data[[type]], y = .data[[tax_level]], fill = MMS_Abundance)) +
    ggplot2::geom_tile(color = "grey",
                       linewidth = 1.0,
                       linetype = 1) +
    ggplot2::scale_fill_gradient(low = "white", high = "red") +
    ggplot2::labs(y = NULL, x = NULL) +
    ggplot2::theme_void() +
    ggplot2::theme(
      axis.ticks.x = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      axis.line.y = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(size = 10, color = "black"),
      axis.text.x = ggplot2::element_text(
        margin = ggplot2::margin(r = 0),
        angle = 90,
        vjust = 0.5,
        hjust = 1
      ),
      axis.text.y = ggplot2::element_blank(),
      legend.title = ggplot2::element_blank(),
      legend.position = "top",
      legend.key.size = grid::unit(0.2, "cm"),
      legend.direction = "vertical",
      legend.justification = "left",
      legend.text = ggplot2::element_text(size = 8, face = "bold"),
      legend.box.just = "right",
      plot.margin = ggplot2::margin(0, 0.5, 0.5, 0, unit = "cm")
    )
  
  return(heat)
}

#' p-value text column plot
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param df See original script.
#' @param adj See original script.
#' @export
plot_p_values <- function(df, adj) {
  label_val <- NA
  if(adj == "Yes"){
    label_val <- "p.adj"
  } else if(adj == "No") {
    label_val <- "p.val"
  }
  
  
  p_val.p <- df %>% 
    ggplot() + 
    geom_text(aes(fil, rank,
                  label = ifelse(df[,label_val] < 0.001, "< 0.001", round(df[,label_val], 3))),
              fontface = ifelse(df[,label_val] < 0.05, "bold", "plain")
    )  +
    labs(x = paste(label_val), y = NULL) + 
    scale_y_discrete(position = "right") + 
    theme(axis.ticks = ggplot2::element_blank(),
          axis.line = ggplot2::element_blank(),
          panel.grid.major.y = ggplot2::element_blank(),
          panel.grid.major.x = ggplot2::element_blank(),
          panel.background = ggplot2::element_blank(),
          axis.text = ggplot2::element_blank(),
          plot.margin = ggplot2::unit(c(0,0.2, 0, 0), "cm"),
          legend.position = "non")
  print(p_val.p)
  return(p_val.p)
}

#' Log2 fold change bar plot
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param df See original script.
#' @param tax_level See original script.
#' @param col See original script.
#' @export
log2fold_bar <- function(df, tax_level, col){
  # logfold_bar: Log2 fold change
  tax_list <- unique(df[, tax_level])
  df2 <- data.frame(row.names = tax_list, tax = tax_list)
  
  for (i in tax_list) {
    Mean.df <- df[df[, tax_level] %in% i, ]$Mean
    df2[df2$tax %in%i, "log_2_fold_change"] <- log2(Mean.df[1]/Mean.df[2]) 
  }
  
  
  logfold_df <- df2 %>% 
    dplyr::mutate(new_col = case_when(
      is.nan(log_2_fold_change) ~ "0",
      is.infinite(log_2_fold_change) & log_2_fold_change > 0 ~ "> 0",
      is.infinite(log_2_fold_change) & log_2_fold_change < 0 ~ "< 0",
      log_2_fold_change < 0 ~ "< 0",
      log_2_fold_change >= 0 ~ "> 0" ))
  logfold_df$new_col <- factor(logfold_df$new_col, levels =  c("> 0", "< 0", "0"))
  
  
  ggplot(logfold_df, aes(x = tax, y = log_2_fold_change, fill = new_col)) + 
    geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.8) + 
    GGally::geom_stripped_cols() + 
    labs(y = 'LFC', x =NULL ) +  ################
    theme_classic() +
    scale_fill_manual(values = col) + # Update color values
    scale_color_manual(values = col)+ 
    theme(axis.ticks.y = element_blank(),
          axis.line.y = element_blank(),
          axis.line.x = element_line(size = 0.5),
          axis.ticks.x = element_line(size = 0.5),
          panel.grid.major.y = element_blank(),
          panel.grid.major.x = element_blank(),
          axis.text = element_text(size = 10,color = "black"),
          axis.text.y = element_blank(),
          axis.text.x = element_text(size = 10, color = "black",margin = margin(b = 6)),
          axis.title.x = element_text(size = 11,color = "black", hjust = 0.5),
          legend.position = "non") + 
    geom_hline(ggplot2::aes(yintercept = 0), linetype = "dashed", color = "black") + 
    ggplot2::coord_flip()
}

#' Species-level mean abundance plot
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param melt See original script.
#' @param taxa See original script.
#' @param tax_otu See original script.
#' @param type See original script.
#' @param palet See original script.
#' @param Phylum See original script.
#' @export
mean_plot.sp <- function(melt,
                         taxa = "Genus",
                         tax_otu ,
                         type = "Group",
                         palet,
                         Phylum = c("Show")){
  
  #### Function  #### __________________________________________________________
  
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
    tax.summary3  <- tax.summary2 %>%
      dplyr::mutate( is_other = Species == paste0(Genus, "_other")) %>%
      dplyr::arrange( Phylum, Genus, desc(is_other), Species) %>%
      dplyr::select(-is_other)  # 최종적으로는 is_other 컬럼 제거
    
    Species_order <- tax.summary3 %>% pull(Species)
    
    # Species level
    melt.3 <- melt.2
    melt.3[ ,taxa] <- factor(melt.3[,taxa], levels = rev(c(Species_order)))
    # melt.3[ ,taxa] %>% unique
    
    
    return(out = list(df=melt.3, tax_summary = tax.summary3) )
    
  }
  
  
  #### Run #### ________________________________________________________________
  
  
  # 1. Processing 
  out1 <- F1.Process_data(melt = melt, taxa = taxa, otu = tax_otu)
  
  # 2. Mean_Abundance_Calculation
  df <- Mean_Abundance_Calculation(ps.mlt3=out1$df, 
                                   tax_level=taxa, 
                                   type=type)
  type_num <- length(unique(df[,type]))
  
  # 4.Graph Generation
  
  if(type_num>2){
    mean_bar <- generate_mean_bar(df = df, tax_level = taxa, type = type, col = palet)
    kruskal_df <- kruskal_wallis_test(out1$df, type, tax_level=taxa)
    p_val_ano <- plot_p_values(df=kruskal_df, adj = "No") 
    p_adj_ano <- plot_p_values(df=kruskal_df, adj = "Yes")
    heatmap <- generate_heatmap2(melt2 = out1$df, tax_level = taxa, type = type)  # [jbsm fix] generate_heatmap/out_data2 did not exist (error with >2 groups)
    statistical_result <- kruskal_df
    
    
  } else if(type_num==2){
    
    mean_bar <- generate_mean_bar(df = df, tax_level = taxa, type = type, col = palet)
    logfold_bar <- log2fold_bar(df = df, tax_level = taxa, col = palet)
    wilcoxon_df <- wilcoxon_test(data = out1$df, 
                                 type = type,
                                 tax_level = taxa)
    p_val_ano <- plot_p_values(df = wilcoxon_df, adj = "No") 
    p_adj_ano <- plot_p_values(df = wilcoxon_df, adj = "Yes")
    statistical_result <- wilcoxon_df
    
  }
  
  
  # 5. Show plot
  if(type_num>2){
    plot <- mean_bar + heatmap + p_val_ano + p_adj_ano +
      patchwork::plot_layout(ncol = 4, nrow = 1, widths = c(1.3, 0.4, 0.4,0.4))
    
  } else if(type_num==2){
    plot <- mean_bar + logfold_bar + p_val_ano + p_adj_ano +
      patchwork::plot_layout(ncol = 4, nrow = 1, widths = c(1.3, 0.4, 0.4,0.4))
    
  }
  
  
  
  out =  list(plot = plot, 
              statistical_result = statistical_result, 
              df=df )
  return(out)
  
}

#' Wilcoxon volcano plot (p and BH)
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param ph_glom See original script.
#' @param tax_rank See original script.
#' @param comparision See original script.
#' @param compar1 See original script.
#' @param compar2 See original script.
#' @param x_lim See original script.
#' @param y_lim See original script.
#' @param mycolors See original script.
#' @param lfc See original script.
#' @export
volcano_plot <- function(ph_glom , tax_rank, comparision, compar1, compar2, x_lim = 6, y_lim=2.5, 
                         mycolors =c("blue", "red", "grey"), lfc = 1 ) {
  
  sample_d <- sample_data(ph_glom) %>% data.frame()
  if ( !c(compar1) %in% sample_d[, comparision] ) { cat("Compar1 is not in Comparision column")
  } else if ( !c(compar2) %in% sample_d[, comparision] ) { cat("Compar2 is not in Comparision column") }  # [jbsm fix] checked compar1 twice
  
  tax_d <- tax_table(ph_glom)  %>% as.data.frame() 
  otu_d <- otu_table(ph_glom)  %>% as.data.frame() 
  table_ot <- merge(tax_d, otu_d, by = "row.names") %>%
    column_to_rownames("Row.names")
  
  otu_table <- table_ot[, c(tax_rank, colnames(otu_d))]
  
  
  summarize_otu_table <- function(otu_table) {
    summarized_table <- aggregate(as.formula(glue(". ~ ", tax_rank)), data = otu_table, 
                                  FUN = function(x) sum(x))
    return(summarized_table)
  }
  
  # 함수 적용
  result <- summarize_otu_table(otu_table)
  result <- result %>% column_to_rownames(tax_rank)
  
  
  
  table <- result %>% as.matrix %>% t()
  
  p_value <- apply(table, 2,
                   function(x){wilcox.test(as.numeric(x[sample_d[,comparision] == compar1]),
                                           as.numeric(x[sample_d[,comparision] == compar2]),
                                           correct = F)$p.value})
  # print(p_value)
  
  
  table.2 <- cbind(table %>% t() %>% data.frame(), data.frame(p_value))
  table.2$q_value <- p.adjust(table.2$p_value, "BH")
  
  table_compar1 <- table[sample_d[,comparision] == compar1, ]
  table_compar2 <- table[sample_d[,comparision] == compar2, ]
  
  mean.compar1 <- colMeans(data.matrix(table_compar1))
  mean.compar2 <- colMeans(data.matrix(table_compar2))
  
  table.2$log2fold_1_2 <- log2(mean.compar1/mean.compar2)
  
  # Nan, Inf 제거
  # table.3 <- table.2[!is.infinite(rowSums(table.2)),]
  table.3 <- table.2[!is.nan(rowSums(table.2)),]
  table.3$threshold <- table.3$p_value < 0.05
  table.3$BH_threshold <- table.3$q_value < 0.05
  table.3$fold_threshold <- abs(table.3$log2fold_1_2) > lfc
  
  # sort 
  table.3_ord <- table.3[order(table.3$p_value), ] 
  table.3_ord$fold_change <- table.3_ord$log2fold_1_2 > 0
  table.3_ord$Species <- rownames(table.3_ord)
  
  # p-value cutoff
  table.3_ord$DA <- NA
  table.3_ord[table.3_ord$log2fold_1_2 > 0 & 
                table.3_ord$fold_threshold == T &  
                table.3_ord$threshold == T, "DA"] <- compar1
  table.3_ord[table.3_ord$log2fold_1_2 < 0 & 
                table.3_ord$fold_threshold == T&
                table.3_ord$threshold == T, "DA"] <- compar2
  
  table.3_ord$DA[is.na(table.3_ord$DA)] <- "Not Sig"
  # table.3_ord$DA %>% table()
  
  # q-value cutoff
  table.3_ord$BH_DA <- NA
  table.3_ord[table.3_ord$log2fold_1_2 > 0 & 
                table.3_ord$fold_threshold == T &  
                table.3_ord$BH_threshold == T, "BH_DA"] <- compar1
  table.3_ord[table.3_ord$log2fold_1_2 < 0 & 
                table.3_ord$fold_threshold == T&
                table.3_ord$BH_threshold == T, "BH_DA"] <- compar2
  
  table.3_ord$BH_DA[is.na(table.3_ord$BH_DA)] <- "Not Sig"
  
  ## Change point color (https://biocorecrg.github.io/CRG_RIntroduction/volcano-plots.html)
  
  names(mycolors) <- c(compar2, compar1, "Not Sig")
  
  p1 <- ggplot(table.3_ord, aes(x=log2fold_1_2, y=-log10(p_value)) )  +
    geom_point(aes(colour=DA, alpha = fold_threshold)) +
    geom_hline(yintercept=-log10(0.05), linetype="dashed") +
    geom_vline(xintercept = 1, linetype="dotted") +
    geom_vline(xintercept = -1, linetype="dotted") +
    geom_text_repel(aes(label = ifelse(fold_threshold == T &  threshold == T, Species, "")),
                    max.overlaps =15 ) +
    ylim(0, y_lim) +
    xlim(-x_lim, x_lim) +
    scale_alpha_manual(values=c(0.3, 1)) +
    scale_shape_manual(values=c(16, 15)) +
    scale_color_manual(values=mycolors) +
    xlab("Log2 fold change") + 
    ylab("-Log10 p-value") +
    theme_bw() + 
    theme(legend.position = "right",
          plot.title = element_text(size = rel(1.5), hjust = 0.5),
          axis.text.x = element_text(size=10),
          axis.text.y = element_text(size=10),
          axis.title = element_text(size=10))  
  
  p2 <- ggplot(table.3_ord, aes(x=log2fold_1_2, y=-log10(q_value)) )  +
    geom_point(aes(colour=BH_DA, alpha = fold_threshold)) +
    geom_hline(yintercept=-log10(0.05), linetype="dashed") +
    geom_vline(xintercept = 1, linetype="dotted") +
    geom_vline(xintercept = -1, linetype="dotted") +
    geom_text_repel(aes(label = ifelse(fold_threshold == T &  BH_threshold == T, Species, "")),
                    max.overlaps =15 ) +
    ylim(0, y_lim) +
    xlim(-x_lim, x_lim) +
    scale_alpha_manual(values=c(0.3, 1)) +
    scale_shape_manual(values=c(16, 15)) +
    scale_color_manual(values=mycolors) +
    xlab("Log2 fold change") + 
    ylab("-Log10 p-value (FDR)") +
    theme_bw() + 
    theme(legend.position = "right",
          plot.title = element_text(size = rel(1.5), hjust = 0.5),
          axis.text.x = element_text(size=10),
          axis.text.y = element_text(size=10),
          axis.title = element_text(size=10))  
  
  return(out = list(Original=p1, 
                    BH_FDR_correction=p2)
  )
  
  
  
}

#' Volcano plot aggregated by rank with top-N labels
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param ps See original script.
#' @param rank See original script.
#' @param group_col See original script.
#' @param g1 See original script.
#' @param g2 See original script.
#' @param x_lim See original script.
#' @param y_lim See original script.
#' @param lfc See original script.
#' @param alpha See original script.
#' @param top_N See original script.
#' @param mycolors See original script.
#' @param pseudocount See original script.
#' @export
volcano_by_rank <- function(ps, rank = "Species",
                            group_col = "Kit", g1, g2,
                            x_lim = 6, y_lim = 4,
                            lfc = 1, alpha = 0.05,
                            top_N = 15,
                            mycolors = c("blue", "red", "grey"),
                            pseudocount = 1e-8) {
  
  # 0) 방어 코드: 메타/랭크/그룹 존재 확인
  stopifnot(!is.null(tax_table(ps)), !is.null(sample_data(ps)))
  md <- data.frame(sample_data(ps), check.names = FALSE)
  if (!all(c(group_col) %in% colnames(md))) stop("group_col not in metadata")
  if (!all(c(g1, g2) %in% md[[group_col]])) stop("Group levels not found in metadata")
  if (!(rank %in% colnames(tax_table(ps)))) stop("rank not found in tax_table")
  
  # 1) OTU 방향 보정
  if (!taxa_are_rows(ps)) ps <- t(ps)
  
  # 2) 행집계로 빠르게 rank별 합계
  otu_mat <- as(otu_table(ps), "matrix")        # taxa x samples
  ranks <- as.character(tax_table(ps)[, rank])
  ranks[is.na(ranks) | ranks == ""] <- paste0("Unclassified_", rank)
  
  agg <- rowsum(otu_mat, group = ranks, reorder = TRUE)  # (rank_group x samples)
  tab <- t(agg)                                          # (samples x rank_group)
  tab <- as.matrix(tab)
  
  # 3) 두 그룹 인덱스
  idx1 <- which(md[[group_col]] == g1)
  idx2 <- which(md[[group_col]] == g2)
  if (length(idx1) < 1L || length(idx2) < 1L) stop("Not enough samples per group")
  
  # 4) 통계량 계산
  pvals <- apply(tab, 2, function(x) {
    suppressWarnings(
      wilcox.test(as.numeric(x[idx1]), as.numeric(x[idx2]), correct = FALSE)$p.value
    )
  })
  qvals <- p.adjust(pvals, method = "BH")
  
  mean1 <- colMeans(tab[idx1, , drop = FALSE])
  mean2 <- colMeans(tab[idx2, , drop = FALSE])
  log2FC <- log2((mean1 + pseudocount) / (mean2 + pseudocount))
  
  df <- tibble::tibble(
    Feature  = colnames(tab),
    p_value  = pvals,
    q_value  = qvals,
    mean_g1  = as.numeric(mean1),
    mean_g2  = as.numeric(mean2),
    log2FC   = as.numeric(log2FC)
  ) %>%
    filter(!is.na(log2FC) & is.finite(log2FC))
  
  # 5) 라벨/임계치
  df <- df %>%
    mutate(
      threshold    = (p_value < alpha) & (abs(log2FC) > lfc),
      BH_threshold = (q_value < alpha) & (abs(log2FC) > lfc),
      DA    = dplyr::case_when(threshold    & log2FC > 0 ~ g1,
                               threshold    & log2FC < 0 ~ g2,
                               TRUE ~ "Not Sig"),
      BH_DA = dplyr::case_when(BH_threshold & log2FC > 0 ~ g1,
                               BH_threshold & log2FC < 0 ~ g2,
                               TRUE ~ "Not Sig"),
      neglog10p = -log10(p_value),
      neglog10q = -log10(q_value)
    )
  
  # 6) 레이블 선택 함수
  select_top <- function(dat, flag_col, side = c("pos","neg"), topN = 15) {
    side <- match.arg(side)
    base <- dat %>%
      filter(.data[[flag_col]],
             if (side == "pos") log2FC > 0 else log2FC < 0) %>%
      arrange(p_value, desc(abs(log2FC)))
    head(base$Feature, topN)
  }
  
  if (top_N > 0) {
    labels <- unique(c(
      select_top(df, "threshold",    "pos", top_N),
      select_top(df, "threshold",    "neg", top_N),
      select_top(df, "BH_threshold", "pos", top_N),
      select_top(df, "BH_threshold", "neg", top_N)
    ))
    df$label <- ifelse(df$Feature %in% labels, df$Feature, "")
  } else {
    df$label <- ifelse(df$threshold | df$BH_threshold, df$Feature, "")
  }
  
  # 7) 색상 매핑 고정 (comp2, comp1, Not Sig 순서)
  #  - 여기서는 g2, g1, Not Sig 순으로 고정
  pal <- setNames(mycolors, c(g2, g1, "Not Sig"))
  
  make_plot <- function(dat, yvar = c("neglog10p","neglog10q"), sig_col) {
    yvar <- match.arg(yvar)
    dat[[sig_col]] <- factor(dat[[sig_col]], levels = c(g2, g1, "Not Sig"))
    
    ggplot(dat, aes(x = log2FC, y = .data[[yvar]])) +
      geom_point(aes(color = .data[[sig_col]], alpha = abs(log2FC) > lfc)) +
      geom_hline(yintercept = -log10(alpha), linetype = "dashed") +
      geom_vline(xintercept = c(-lfc, lfc), linetype = "dotted") +
      xlim(-x_lim, x_lim) + ylim(0, y_lim) +
      scale_color_manual(values = pal, drop = FALSE) +
      scale_alpha_manual(values = c(`FALSE` = 0.3, `TRUE` = 1)) +
      ggrepel::geom_text_repel(aes(label = label),
                               max.overlaps = 100,
                               box.padding = 0.5,
                               min.segment.length = 0) +
      labs(x = "Log2 fold change", y = if (yvar=="neglog10p") "-Log10 p-value" else "-Log10 q-value (FDR)",
           color = "Direction", alpha = paste0("|log2FC|>", lfc)) +
      theme_bw()
  }
  
  list(
    p_plot = make_plot(df, "neglog10p",  "DA"),
    q_plot = make_plot(df, "neglog10q",  "BH_DA"),
    data   = df %>% arrange(q_value, desc(abs(log2FC)))
  )
}

#' Sample-based Kruskal and pairwise Wilcoxon per taxon
#'
#' Original: ca_functions.R (see file header for source repository).
#' @param ps See original script.
#' @param tax_level See original script.
#' @param group_column See original script.
#' @param output_path See original script.
#' @export
Calculate_P_Values_sample_based <- function(ps, tax_level, group_column, output_path){
  
  df <- make_abund_table(ps, tax_level, group_column)
  
  taxa <- colnames(df)[ !(colnames(df) %in% c("Sample", group_column)) ]
  
  total_results <- list()
  
  for(taxon in taxa){
    
    vec <- df[[taxon]]
    grp <- df[[group_column]]
    
    # Kruskal
    kruskal_p <- kruskal.test(vec ~ grp)$p.value
    
    # Pairwise Wilcoxon
    pw <- pairwise.wilcox.test(vec, grp, p.adjust.method = "BH")
    
    # 결과 정리
    # [jbsm fix] with >= 3 groups the p-value matrix was flattened against row names only,
    # so Comparison labels did not match the p-values
    pm <- pw$p.value
    res <- data.frame(
      Taxon = taxon,
      Comparison = paste(rownames(pm)[row(pm)], colnames(pm)[col(pm)], sep = " vs "),
      Wilcox_p = as.vector(pm),
      Kruskal_p = kruskal_p,
      stringsAsFactors = FALSE
    )
    res <- res[!is.na(res$Wilcox_p), ]
    
    total_results[[taxon]] <- res
  }
  
  out <- dplyr::bind_rows(total_results)
  
  # write.csv(out, paste0(output_path, "Taxa_stats_sample_based_", tax_level, ".csv"),
  #           row.names = FALSE)
  
  return(out)
}

#' ANCOM-BC2 LFC bar plots with p/q
#'
#' Original: swab_functions.R (see file header for source repository).
#' @param res See original script.
#' @param prefix See original script.
#' @param adj See original script.
#' @param color_mode See original script.
#' @param custom_colors See original script.
#' @param direction_labels See original script.
#' @export
make_barplots_with_p <- function(
    res,
    prefix,
    adj = "Yes",              # "Yes" = q, "No" = p
    color_mode = "direction",
    custom_colors = NULL,
    direction_labels = c("Up" = "Up", "Down" = "Down")) {
  
  
  df <- res %>% select(taxon, contains(prefix))
  
  diff_cols <- grep("^diff_", names(df), value = TRUE)
  lfc_cols  <- grep("^lfc_", names(df), value = TRUE)
  qval_cols <- grep("^q_", names(df), value = TRUE)
  pval_cols <- grep("^p_", names(df), value = TRUE)
  
  
  df$taxon <- str_replace_all(df$taxon, "Unclassified", "unclassified")
  df_lfc <- df %>%
    select(taxon, all_of(lfc_cols)) %>%
    pivot_longer(-taxon, names_to = "group", values_to = "value") %>%
    mutate(group = gsub("^lfc_", "", group))
  
  df_diff <- df %>%
    select(taxon, all_of(diff_cols)) %>%
    pivot_longer(-taxon, names_to = "group", values_to = "diff") %>%
    mutate(group = gsub("^diff_", "", group))
  
  df_q <- df %>%
    select(taxon, all_of(qval_cols)) %>%
    pivot_longer(-taxon, names_to = "group", values_to = "q") %>%
    mutate(group = gsub("^q_", "", group))
  
  df_p <- df %>%
    select(taxon, all_of(pval_cols)) %>%
    pivot_longer(-taxon, names_to = "group", values_to = "p") %>%
    mutate(group = gsub("^p_", "", group))
  
  df_final <- df_lfc %>%
    left_join(df_diff, by = c("taxon", "group")) %>%
    left_join(df_p, by = c("taxon", "group")) %>%
    left_join(df_q, by = c("taxon", "group"))
  
  
  df_final <- df_final %>%
    filter(abs(value) >= 1)
  
  if (nrow(df_final) == 0) {
    message("No taxa with |LFC| ≥ 1.")
    return(NULL)
  }
  
  df_final <- df_final %>%
    mutate(
      sig = case_when(is.na(q) ~ "", q < 0.001 ~ "***", q < 0.01  ~ "**", q < 0.05  ~ "*", TRUE ~ ""),
      alpha_val = ifelse(!is.na(q) & q < 0.05, 1, 0.3)
    )
  
  df_final <- df_final %>%
    mutate(color_var = NA_character_)
  
  if (color_mode == "direction") {
    df_final <- df_final %>%
      mutate(color_var = ifelse(value > 0, "Up", "Down")) %>%
      mutate(color_var = recode(color_var, !!!direction_labels))
    
    if (is.null(custom_colors)) {
      custom_colors <- setNames(c("#E64B35", "#4DBBD5"), unname(direction_labels))
    }
  }
  
  if (adj == "Yes") {
    df_final$plot_p <- df_final$q
    label_name <- "q"
  } else {
    df_final$plot_p <- df_final$p
    label_name <- "p"
  }
  
  
  groups <- unique(df_final$group)
  
  plots <- lapply(groups, function(g) {
    sub_df <- df_final %>% filter(group == g)
    
    sub_df <- sub_df %>%
      arrange(value) %>%   # asc
      mutate(taxon = factor(taxon, levels = taxon))
    
    p1 <- ggplot(sub_df,
                 aes(
                   x = taxon,
                   y = value,
                   fill = color_var,
                   alpha = alpha_val
                 )) +
      
      geom_col(color = "black") +
      scale_fill_manual(values = custom_colors) +
      scale_alpha_identity() +
      coord_flip() +
      labs(
        x = NULL,
        y = "LFC"
      ) +
      theme_classic() +
      # .shared_theme()+
      theme(
        plot.title = element_text(hjust = 0.5),
        legend.position = "bottom",
        legend.title = element_blank()
      ) #  + xlim(-5, +5)
    
    p2 <- ggplot(sub_df) +
      geom_text(aes(
        x = 1,
        y = taxon,
        label = paste0(
          ifelse(plot_p < 0.001, "<0.001", sprintf("%.3f", plot_p)),
          case_when(
            plot_p < 0.001 ~ "***",
            plot_p < 0.01  ~ "**",
            plot_p < 0.05  ~ "*",
            TRUE ~ ""
          )
        )
      )) +
      # .shared_theme() +
      theme_void() + 
      labs(x = "q-value") + 
      theme(axis.title.x = element_text())
    
    p1 + p2 + plot_layout(widths = c(4, 1))
  })
  
  final_plot <- wrap_plots(plots, nrow = 1)
  
  return(list(data = df_final, plot = final_plot))
}

#' ANCOM-BC2 supplementary table with prevalence
#'
#' Original: swab_functions.R (see file header for source repository).
#' @param res See original script.
#' @param ps See original script.
#' @param term See original script.
#' @param group_var See original script.
#' @param comparison_level See original script.
#' @param comparison_name See original script.
#' @param taxonomic_level See original script.
#' @param tax_rank See original script.
#' @param reference_level See original script.
#' @export
make_ancombc_supp_table <- function(res,
                                    ps,
                                    term,
                                    group_var,
                                    comparison_level,
                                    comparison_name,
                                    taxonomic_level,
                                    tax_rank = NULL,
                                    reference_level = NULL) {
  
  lfc_col <- paste0("lfc_", term)
  se_col <- paste0("se_", term)
  W_col <- paste0("W_", term)
  p_col <- paste0("p_", term)
  q_col <- paste0("q_", term)
  diff_col <- paste0("diff_", term)
  diff_robust_col <- paste0("diff_robust_", term)
  
  required_cols <- c("taxon", lfc_col, se_col, W_col, p_col, q_col, diff_col)
  missing_cols <- setdiff(required_cols, colnames(res))
  
  if (length(missing_cols) > 0) {
    stop(
      paste0(
        "Missing columns in ANCOM-BC2 result: ",
        paste(missing_cols, collapse = ", ")
      )
    )
  }
  
  res_sig <- res %>%
    dplyr::transmute(
      comparison = comparison_name,
      taxonomic_level = taxonomic_level,
      taxon = as.character(taxon),
      log_fold_change = .data[[lfc_col]],
      standard_error = .data[[se_col]],
      ci_lower = .data[[lfc_col]] - 1.96 * .data[[se_col]],
      ci_upper = .data[[lfc_col]] + 1.96 * .data[[se_col]],
      test_statistic_W = .data[[W_col]],
      p_value = .data[[p_col]],
      adjusted_p_value = .data[[q_col]],
      differential_abundance = .data[[diff_col]],
      robust_differential_abundance = if (diff_robust_col %in% colnames(res)) {
        .data[[diff_robust_col]]
      } else {
        NA
      }
    )
  
  if (nrow(res_sig) == 0) {
    return(res_sig)
  }
  
  prev_df <- calculate_prevalence(
    ps = ps,
    taxa = res_sig$taxon,
    group_var = group_var,
    comparison_level = comparison_level,
    reference_level = reference_level,
    tax_rank = tax_rank
  )
  
  res_sig <- res_sig %>%
    dplyr::left_join(prev_df, by = "taxon") %>%
    dplyr::mutate(
      enriched_in = ifelse(
        log_fold_change > 0,
        comparison_level,
        reference_level
      )
    ) %>%
    dplyr::mutate(
      across(
        c(
          log_fold_change,
          standard_error,
          ci_lower,
          ci_upper,
          test_statistic_W,
          p_value,
          adjusted_p_value
        ),
        ~ round(., 4)
      )
    )
  
  return(res_sig)
}

#' @noRd
calculate_prevalence <- function(ps, taxa, group_var, comparison_level,
                                 reference_level = NULL, tax_rank = NULL) {
  otu <- as(otu_table(ps), "matrix")
  if (!taxa_are_rows(ps)) otu <- t(otu)
  if (!is.null(tax_rank)) {
    lab <- as.character(tax_table(ps)[rownames(otu), tax_rank])
    otu <- rowsum(otu, lab)
  }
  meta <- data.frame(sample_data(ps))
  grp <- as.character(meta[[group_var]])
  out <- data.frame(taxon = as.character(taxa), stringsAsFactors = FALSE)
  ref_name <- if (is.null(reference_level)) "reference" else reference_level
  comp_s <- rownames(meta)[grp == comparison_level]
  ref_s <- if (is.null(reference_level)) rownames(meta)[grp != comparison_level] else rownames(meta)[grp == reference_level]
  prev <- function(s) round(rowSums(otu[, s, drop = FALSE] > 0) / length(s) * 100, 1)
  out[[paste0("prevalence_", comparison_level, "_pct")]] <- unname(prev(comp_s)[out$taxon])
  out[[paste0("prevalence_", ref_name, "_pct")]] <- unname(prev(ref_s)[out$taxon])
  out
}
