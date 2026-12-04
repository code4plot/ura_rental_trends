require(rdrop2)
require(tibble)

## Lightweight replacement for rdrop2::drop_dir()
##
## drop_dir() wraps the internal helper rdrop2:::drop_list_folder() and then
## flattens every entry with LinearizeNestedList() + dplyr::bind_rows(). That
## flattening step is fragile (it breaks on entries with differing/nested
## fields), and when results are paginated drop_dir() calls
## drop_list_folder_continue() *without* passing dtoken, so it silently falls
## back to the default token. This helper calls the lower-level list_folder
## endpoints directly, always passes dtoken, and only keeps the fields the app
## actually uses.
drop_list_dir <- function(path = "", dtoken){
  ## path   - Dropbox folder to list (with or without leading slash)
  ## dtoken - dropbox auth token
  ## returns a tibble with one row per entry in the folder:
  ##   .tag, name, path_display, path_lower, server_modified (POSIXct, UTC), size

  # list_folder expects "" for the root and "/path" (no trailing slash) otherwise
  path <- gsub("/+$", "", path)
  if(nzchar(path) && !startsWith(path, "/")){
    path <- paste0("/", path)
  }

  content <- rdrop2:::drop_list_folder(path, dtoken = dtoken)
  entries <- content$entries
  while(isTRUE(content$has_more)){
    content <- rdrop2:::drop_list_folder_continue(content$cursor, dtoken = dtoken)
    entries <- c(entries, content$entries)
  }

  field <- function(e, f, default = NA_character_){
    if(is.null(e[[f]])) default else e[[f]]
  }

  tibble(
    .tag            = vapply(entries, field, character(1), f = ".tag"),
    name            = vapply(entries, field, character(1), f = "name"),
    path_display    = vapply(entries, field, character(1), f = "path_display"),
    path_lower      = vapply(entries, field, character(1), f = "path_lower"),
    server_modified = as.POSIXct(
      vapply(entries, field, character(1), f = "server_modified"),
      format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    size            = vapply(entries, function(e) as.numeric(field(e, "size", NA_real_)), numeric(1))
  )
}
