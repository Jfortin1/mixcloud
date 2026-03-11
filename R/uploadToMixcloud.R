#' Upload a mix to Mixcloud using the Mixcloud API
#'
#' Upload an MP3 file to Mixcloud using the official Mixcloud upload API.
#' This function sends a multipart POST request with the audio file and
#' associated metadata, including an optional cover image, description,
#' tags, and optional track markers / sections.
#'
#' Tags are submitted using the field names expected by the Mixcloud API
#' (for example \code{tags-0-tag}, \code{tags-1-tag}, etc.). Sections are
#' likewise converted to Mixcloud section fields such as
#' \code{sections-0-start_time}, \code{sections-0-artist}, and
#' \code{sections-0-song}.
#'
#' @param mp3File Character string. Path to the MP3 file to upload.
#'
#' @param imageFile Character string. Path to the cover image file. If
#' \code{NULL}, no image is uploaded.
#'
#' @param title Character string. Title of the mix.
#'
#' @param description Character string. Description of the mix.
#'
#' @param tags Character vector of tags associated with the upload.
#' Mixcloud currently allows at most five tags. Empty strings and
#' \code{NA} values are removed before submission.
#'
#' @param token Character string. Mixcloud API access token.
#'
#' @param sections Optional \code{data.frame} containing track markers or
#' chapter markers to upload with the mix. Each row corresponds to one
#' section. Column names should match the field names expected by the
#' Mixcloud API, for example \code{start_time}, \code{artist},
#' \code{song}, or \code{chapter}. Missing values (\code{NA}) and empty
#' strings are ignored.
#'
#' @return An \code{httr} response object returned by \code{httr::POST()}.
#' If the request fails, the function throws an error containing the HTTP
#' status code and the response body returned by the Mixcloud API.
#'
#' @details
#' The function performs several validation steps before uploading:
#' \itemize{
#'   \item it checks that \code{token} is provided;
#'   \item it checks that \code{mp3File} exists;
#'   \item it checks that \code{imageFile} exists, if provided;
#'   \item it checks that \code{tags} is a character vector of length at
#'   most 5;
#'   \item it removes empty and \code{NA} tags before constructing the
#'   request body.
#' }
#'
#' If \code{sections} is provided, each non-missing cell is translated into
#' the Mixcloud API naming scheme. For example, the first row of
#' \code{sections} with columns \code{artist}, \code{song}, and
#' \code{start_time} becomes fields named \code{sections-0-artist},
#' \code{sections-0-song}, and \code{sections-0-start_time}.
#'
#' @examples
#' \dontrun{
#' sections <- data.frame(
#'   start_time = c(0, 120, 420),
#'   chapter = c("Introduction", NA, NA),
#'   artist = c(NA, "Donato Dozzy", "Voices From The Lake"),
#'   song = c(NA, "Track One", "Track Two"),
#'   stringsAsFactors = FALSE
#' )
#'
#' res <- uploadToMixcloud(
#'   mp3File = "mp3s/my_mix.mp3",
#'   imageFile = "pics/cover.png",
#'   title = "Jipito Project - Deep Techno Session",
#'   description = "Live studio recording",
#'   tags = c("techno", "deep", "hypnotic"),
#'   token = "YOUR_ACCESS_TOKEN",
#'   sections = sections
#' )
#'
#' httr::content(res, as = "parsed")
#' }
#'
#' @seealso \code{\link[httr]{POST}}, \code{\link[httr]{upload_file}}
#'
#' @export
#' @importFrom httr upload_file POST content status_code http_error
uploadToMixcloud <- function(mp3File,
                             imageFile = NULL,
                             title = "Title of my mix",
                             description = "Something about the mix",
                             tags = c("My tag1", "My tag2"),
                             token,
                             sections = NULL) {
  
  if (missing(token) || !nzchar(token)) {
    stop("`token` must be provided.")
  }
  
  if (!file.exists(mp3File)) {
    stop("`mp3File` does not exist: ", mp3File)
  }
  
  if (!is.null(imageFile) && !file.exists(imageFile)) {
    stop("`imageFile` does not exist: ", imageFile)
  }
  
  if (!is.character(tags)) {
    stop("`tags` must be a character vector.")
  }
  
  if (length(tags) > 5) {
    stop("Mixcloud allows at most 5 tags.")
  }
  
  tags <- tags[!is.na(tags) & nzchar(tags)]
  
  base_url <- "https://api.mixcloud.com/upload/"
  
  body <- list(
    mp3 = httr::upload_file(mp3File),
    name = title,
    description = description
  )
  
  if (!is.null(imageFile)) {
    body$picture <- httr::upload_file(imageFile)
  }
  
  for (i in seq_along(tags)) {
    body[[sprintf("tags-%d-tag", i - 1)]] <- tags[[i]]
  }
  
  if (!is.null(sections)) {
    body <- c(body, buildMixcloudSections(sections))
  }
  
  res <- httr::POST(
    url = base_url,
    query = list(access_token = token),
    body = body,
    encode = "multipart"
  )
  
  if (httr::http_error(res)) {
    stop(
      "Mixcloud upload failed [", httr::status_code(res), "]: ",
      httr::content(res, as = "text", encoding = "UTF-8")
    )
  }
  
  res
}

#' Build Mixcloud section fields from a data frame
#'
#' Convert a section/tracklist data frame into a named list of fields
#' compatible with the Mixcloud upload API.
#'
#' @param sections A \code{data.frame} where each row corresponds to one
#' section marker and each column corresponds to a Mixcloud field such as
#' \code{start_time}, \code{artist}, \code{song}, or \code{chapter}.
#'
#' @return A named list suitable for inclusion in the body of
#' \code{httr::POST()}.
#'
#' @keywords internal
buildMixcloudSections <- function(sections) {
  if (!is.data.frame(sections)) {
    stop("`sections` must be a data.frame.")
  }
  
  out <- list()
  
  for (i in seq_len(nrow(sections))) {
    row <- sections[i, , drop = FALSE]
    
    for (nm in names(row)) {
      value <- row[[nm]]
      
      if (!is.na(value) && nzchar(as.character(value))) {
        out[[sprintf("sections-%d-%s", i - 1, nm)]] <- as.character(value)
      }
    }
  }
  
  out
}




