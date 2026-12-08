# Functions are kept as in the original scripts.
#   [jbsm fix]    = error / bug fix (approved)
#   [jbsm change] = change requested by the lab (duplicate merge, new option)
# Source of each function is noted in its roxygen header.

#' Not in operator
#'
#' A negation of the \code{\%in\%} operator.
#'
#' @param x vector or list
#' @param y vector or list
#'
#' @return A logical vector indicating if elements of \code{x}
#'   are NOT contained in \code{y}.
#'
#' @examples
#' 1:5 %!in% c(1, 3, 5)
#' @name not_in
#' @export
'%!in%' <- function(x, y) {
  !(x %in% y)
}

#' Format p-value
#'
#' Original: swab_functions.R (see file header for source repository).
#' @param val See original script.
#' @export
format_pval <- function(val) {
  if (val > 0.05) round(val, 3)
  else if (val > 0.001) round(val, 3)
  else "<0.001"
}

#' Format mean +/- SD (%)
#'
#' Original: ca_functions.R (see file header for source repository).
#' @param mean_value See original script.
#' @param sd_value See original script.
#' @export
format_mean_sd <- function(mean_value, sd_value) {
  paste0(sprintf("%.1f", mean_value * 100), " ± ", sprintf("%.1f", sd_value * 100))
}

#' ggplot theme (theme_pubr based)
#'
#' Original: ca_functions.R (see file header for source repository).
#' @param base_size See original script.
#' @export
theme_soyeon <- function(base_size = 12) {
  # theme_classic() +
  theme_pubr()+ 
    theme(
      # axis title
      axis.title.x =  element_text(size = base_size, face = "bold"),
      axis.title.y = element_text(size = base_size, face = "bold"),
      
      axis.text.x = element_text(
        angle = 45,
        hjust = 1,
        vjust = 1,
        size = base_size - 2,
        color = "black"
      ),
      
      axis.text.y = element_text(size = base_size - 2, color = "black"),
      
      # axis line / tick
      axis.line = element_line(color = "black", linewidth = 0.5),
      
      axis.ticks = element_line(color = "black", linewidth = 0.5),
      
      # panel
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      panel.border = element_blank(),
      
      # legend
      legend.title = element_text(size = base_size - 1, face = "bold"),
      
      legend.text = element_text(size = base_size - 2),
      
      legend.position = "right",
      
      # facet
      strip.background = element_rect(
        fill = "grey90",
        color = "black",
        linewidth = 0.5
      ),
      
      strip.text = element_text(size = base_size - 1, face = "bold"),
      
      # plot title
      plot.title = element_text(
        size = base_size + 2,
        face = "bold",
        hjust = 0.5
      ),
      
      # margin
      plot.margin = margin(
        t = 10,
        r = 10,
        b = 10,
        l = 10
      )
    )
}

#' Save ggplot to pptx (editable)
#'
#' Original: ffm_260622_functions.R (see file header for source repository).
#' @param ggplot_object See original script.
#' @param path See original script.
#' @param filename See original script.
#' @param slide_layout See original script.
#' @param slide_theme See original script.
#' @param width See original script.
#' @param height See original script.
#' @param left See original script.
#' @param top See original script.
#' @export
save_ggplot_to_pptx <- function(ggplot_object, 
                                path, 
                                filename,
                                slide_layout = "Title and Content", 
                                slide_theme = "Office Theme",
                                width = 8, height = 6,
                                left = 0, top = 0) {
  # 파일 경로 완성
  full_path <- file.path(path, paste0(filename, ".pptx"))
  
  # 편집 가능한 그래프 객체로 변환
  editable_graph <- rvg::dml(ggobj = ggplot_object)
  
  # 파일이 존재하지 않으면 새로 생성
  if (!file.exists(full_path)) {
    read_pptx() %>%
      print(target = full_path)
  }
  
  # 슬라이드 추가 및 그래프 삽입
  read_pptx(full_path) %>%
    add_slide(layout = slide_layout, master = slide_theme) %>%
    ph_with(editable_graph, location = ph_location(
      left = left, top = top,
      width = width, height = height,
      bg = "transparent"
    )) %>%
    print(target = full_path)
}

#' Create an empty PowerPoint file
#'
#' Create a new PowerPoint document and write it to disk.
#'
#' @param path File path to write the .pptx file.
#'
#' @return Invisibly returns \code{path}.
#' @export
#'
#' @examples
#' \dontrun{
#' make_pptx("figure.pptx")
#' }
make_pptx <- function(path) {
  officer::read_pptx() |>
    print(target = path)
  invisible(path)
}

#' Write sessionInfo to file
#'
#' Original: swab_functions.R (see file header for source repository).
#' @param path See original script.
#' @export
write_session_info <- function(path = "./sessionInfo.txt") {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  capture.output(sessionInfo(), file = path)
}
