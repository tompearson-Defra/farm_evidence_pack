#get address for file attachments on gov.uk
get_address = function(addr, file_type, file_number) {
  filePath <- addr
  tmp <- tempfile()
  download.file(filePath, destfile = tmp, quiet=TRUE)
  page <- xml2::read_html(tmp)
  page %>%
    rvest::html_nodes("a") %>%       # find all links
    rvest::html_attr("href") %>%     # get the url
    stringr::str_subset(paste0("\\.", tolower(file_type))) %>% # find those that end in ods/xlsx/csv
    .[[file_number]]                    # look at the first one
}
