require(curl)
require(jsonlite)
require(rdrop2)

get_ura_accesskey <- function(){
  ## URA API AccessKey, read from the URA_ACCESSKEY environment variable
  ## (set via .Renviron locally; written into .Renviron by the deploy workflow)
  key <- Sys.getenv("URA_ACCESSKEY")
  if(!nzchar(key)){
    stop("URA_ACCESSKEY environment variable is not set")
  }
  key
}

get_token <- function(t = "tmp/token.txt",
                      dtoken){
  token_path <- paste0("ura_rental/", t)
  # local folder for the token (e.g. tmp/) is not part of the deployed bundle
  dir.create(dirname(t), recursive = TRUE, showWarnings = FALSE)
  if(drop_exists(token_path, dtoken = dtoken)){
    #print("token exists")
    f <- drop_list_dir(dirname(token_path), dtoken = dtoken)
    f <- f[f$name == basename(token_path), ]
    if(nrow(f) == 1 &&
       difftime(Sys.time(), f$server_modified[1], units = "days") < 1){
      #print("token new")
      drop_download(token_path, t, overwrite = T, dtoken = dtoken)
      return(read_json(t))
      }
    }
  h <- new_handle()
  handle_setheaders(h, "AccessKey" = get_ura_accesskey())
  con <- curl(url = "https://eservice.ura.gov.sg/uraDataService/insertNewToken/v1", handle = h)
  tok <- readLines(con, warn = FALSE)  # response has no trailing newline
  close(con)
  write(tok, file = t)
  drop_upload(file = t, 
              path = "ura_rental/tmp",
              dtoken = dtoken)
  return(get_token(t, dtoken))
  }
  

