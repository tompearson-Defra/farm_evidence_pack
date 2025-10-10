#' Create a Formatted Flextable for UKAMMG Dashboards
#'
#' This function creates a `flextable` object with consistent formatting for use
#' in UKAMMG MS PP dashboards. It includes a two-row header with a title and
#' data date, specified text formatting, and optional sizing for table width and
#' height. This function is designed to be used after the data have been
#' processed and stats computed using the ukammg_load and ukammg_stats (or
#' ukammg_stats_lsprod) functions, respectively.
#'
#' @param table A `data.frame` containing the data to be displayed in the
#'   flextable.
#' @param title A non-empty character string for the table's title (appears in
#'   the top header row).
#' @param data_date A character string indicating the date label (appears below
#'   the title).
#' @param text_formatting A named list with elements:
#'   - `ft_header1_text_prop`: `fp_text` object for the title row formatting.
#'   - `ft_header2_text_prop`: `fp_text` object for the data date formatting.
#'   - `ft_body_text_size`: numeric, font size for the table body and headers.
#' @param ph_width Optional numeric value indicating the total table width (in
#'   cm). If `NULL`, width is not set. This should equal the placeholder (ph)
#'   width in the PP.
#' @param ph_height Optional numeric value indicating the total table height (in
#'   cm). If `NULL`, height is not set. This should equal the placeholder (ph)
#'   height in the PP.
#'
#' @return A `flextable` object with applied formatting, ready for rendering in
#'   PowerPoint.
#'
#' @examples
#' \dontrun{
#' text_formatting <- list(
#'   ft_header1_text_prop = officer::fp_text(font.size = 12, bold = TRUE),
#'   ft_header2_text_prop = officer::fp_text(font.size = 10),
#'   ft_body_text_size = 8
#' )
#'
#' ukammg_flextable(mtcars[1:5, 1:3],
#'                  title = "Vehicle Summary",
#'                  data_date = "Data as of 2023-12-01",
#'                  text_formatting = text_formatting,
#'                  ph_width = 16,
#'                  ph_height = 10)
#' }
#'
#' @export

ukammg_flextable <- function(table, 
                             title, #output_table_title
                             data_date, #date_label
                             text_formatting,
                             ph_width,
                             ph_height) {
  
  #validation===================================================================
  if(!is.data.frame(table)) {
    cli::cli_abort("`table` must be a data frame.")
  }
  
  if(!is.character(title) || nchar(title) == 0) {
    cli::cli_abort("`title` must be a non-empty string.")
  }
  
  if(!is.character(data_date)) {
    cli::cli_abort("`data_date` must be a character.")
  }
  
  if(!is.list(text_formatting) || 
      !all(c("ft_header1_text_prop", "ft_header2_text_prop", "ft_body_text_size") %in% names(text_formatting))) {
    cli::cli_abort("`text_formatting` must be a list containing 'ft_header1_text_prop', 'ft_header2_text_prop' and 'ft_body_text_size'.")
  }
  
  if(!is.null(ph_width) && !is.numeric(ph_width)) {
    cli::cli_abort("`ph_width` must be NULL or numeric.")
  }
  
  if(!is.null(ph_height) && !is.numeric(ph_height)) {
    cli::cli_abort("`ph_height` must be NULL or numeric.")
  }
  
  #get text formatting==========================================================
  ft_header1_text_prop <- text_formatting$ft_header1_text_prop
  ft_header2_text_prop <- text_formatting$ft_header2_text_prop
  ft_body_text_size <-  text_formatting$ft_body_text_size
  
  #make flextable elements======================================================
  
  ft <- flextable::flextable(table)
  
  #create header text
  pars1 <- 
    flextable::as_paragraph(
      flextable::as_chunk(title, props = ft_header1_text_prop)
    )
  
  pars2 <- 
    flextable::as_paragraph(
      flextable::as_chunk(data_date, props = ft_header2_text_prop)
    )
  
  #format final table===========================================================
  #NB: i=rows, j=columns
  ncols <- ncol(table)
  nrows <- nrow(table)
  
  ft <-
    ft %>%
    flextable::add_header_row(values = pars2,
                              colwidths = ncols, 
                              top = TRUE) %>%
    
    flextable::add_header_row(values = pars1,
                              colwidths = ncols, 
                              top = TRUE) %>%
    flextable::fontsize(size = ft_body_text_size, j = 2:ncols) %>% #font size of columns 2:3
    flextable::fontsize(size = ft_body_text_size, j = 1) %>% #font size of column 1
    flextable::fontsize(size = ft_body_text_size, part="header", j = 2:ncols) %>% #font size of header for columns 2:3
    flextable::fontsize(size = ft_body_text_size, part="header", j = 1) %>% #font size of header for column 1
    flextable::align(align = "center", part="header") %>%
    flextable::align(align = "center", part="body") %>%
    flextable::bold(bold = TRUE, j = 1) %>%
    flextable::bold(bold = TRUE, part = "header", j = 1) %>%
    flextable::border_remove() %>%
    #set total table width (all columns equal sizing)
    {if(!is.null(ph_width)) flextable::width(., 
                                             j = 1:ncols, 
                                             ph_width / ncols, 
                                             unit = "cm")
      else . } %>% 
    #set total table height (all columns equal sizing)
    {if(!is.null(ph_height)) flextable::height(.,
                                               i = 1:nrows, 
                                               ph_height / (nrows + 3), 
                                               unit = "cm")    
      else . }
  
  return(ft)
}