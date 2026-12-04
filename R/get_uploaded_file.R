#' get_uploaded_file
#'
#' Downloads all files a participant uploaded in a survey and saves
#' them to disk. Wraps the RemoteControl API method `get_uploaded_files`.
#' If there is more than one file, a running number is appended to
#' `filename` (e.g. "name_1.pdf", "name_2.pdf").
#'
#' @return Invisibly, a character vector of the saved file paths.
#'
#' @param survey_id integer, ID of the survey
#' @param access_token string, the participant's access token. Either
#' `access_token` or `answer_id` must be given.
#' @param filename string, path to save the file to, including file name and
#' extension, e.g. "data/satzungen/08115021_Herrenberg, Stadt.pdf"
#' @param answer_id integer, the response (answer) ID. Use this for surveys
#' without access tokens.
#'
#' @export
get_uploaded_file <- function(survey_id, access_token = NULL, filename,
                              answer_id = NULL){
  if (is.null(access_token) && is.null(answer_id)) {
    stop("Either access_token or answer_id must be given.")
  }
  files_data <- call_limer(method = "get_uploaded_files",
                           params = list(iSurveyID   = survey_id,
                                         sToken      = access_token,
                                         iResponseID = answer_id))
  # Bei Fehlern liefert die API statt Dateien list(status = "...")
  if (!is.null(files_data$status)) {
    stop("LimeSurvey API: ", files_data$status, call. = FALSE)
  }
  if (length(files_data) == 0) {
    id_text <- if(!is.null(access_token)) {
      paste0("access token ", access_token)
    } else {
      paste0("answer ID ", answer_id)
    }
    message("No uploaded files found for survey ", survey_id,
            " and ", id_text, ".")
    return(invisible(NULL))
  }
  base <- tools::file_path_sans_ext(filename)
  base_ext <- tools::file_ext(filename)
  n <- length(files_data)
  saved <- character(n)
  for (i in seq_len(n)) {
    f <- files_data[[i]]
    # Bei mehreren Dateien laufende Nummer anhängen: name_1.pdf, name_2.pdf, ...
    out <- if (n > 1) paste0(base, "_", i) else base
    # Dateiendung der hochgeladenen Originaldatei übernehmen
    ext <- tools::file_ext(f$meta$name)
    if (length(ext) == 1 && nzchar(ext)) {
      out <- paste0(out, ".", tolower(ext))
    } else if (nzchar(base_ext)) {
      out <- paste0(out, ".", base_ext)
    }
    writeBin(jsonlite::base64_dec(f$content), out)
    saved[i] <- out
  }
  invisible(saved)
}

