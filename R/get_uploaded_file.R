library(limer)

#' get_uploaded_file
#'
#' Downloads the first file a participant uploaded in a survey and saves
#' it to disk. Wraps the RemoteControl API method `get_uploaded_files`.
#'
#' @param survey_id integer, ID of the survey
#' @param access_token string, the participant's access token
#' @param filename string, path to save the file to, including file name and
#' extension, e.g. "data/satzungen/08115021_Herrenberg, Stadt.pdf"
#'
#' @export
get_uploaded_file <- function(survey_id, access_token, filename){
  files_data <- call_limer(method = "get_uploaded_files",
                           params = list(iSurveyID   = survey_id,
                                         sToken      = access_token,
                                         iResponseID = NULL))
  if (length(files_data) == 0) {
    message("No uploaded files found for survey ", survey_id,
            " and access token ", access_token, ".")
    return(invisible(NULL))
  }
  f <- files_data[[1]]
  # Dateiendung der hochgeladenen Originaldatei übernehmen
  ext <- tools::file_ext(f$meta$name)
  if (length(ext) == 1 && nzchar(ext)) {
    filename <- paste0(tools::file_path_sans_ext(filename), ".", tolower(ext))
  }
  writeBin(jsonlite::base64_dec(f$content), filename)
}

