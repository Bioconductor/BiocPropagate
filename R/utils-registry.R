## Extractors for parsed registry JSON (lists from
## jsonlite::fromJSON(simplifyVector = FALSE)): missing or null fields give
## NA or character(0), extra fields are ignored.

.reg_chr <- function(x, field) {
    v <- x[[field]]
    if (is.null(v) || !length(v)) NA_character_ else as.character(v[[1L]])
}

.reg_lgl <- function(x, field) {
    v <- x[[field]]
    if (is.null(v) || !length(v)) NA else as.logical(v[[1L]])
}

.reg_num <- function(x, field) {
    v <- x[[field]]
    if (is.null(v) || !length(v)) NA_real_ else as.numeric(v[[1L]])
}

.reg_chrv <- function(x, field) {
    v <- x[[field]]
    if (is.null(v))
        return(character(0L))
    as.character(unlist(v, use.names = FALSE))
}

## job ids are larger than .Machine$integer.max; keep them as digit strings
.reg_job <- function(x, field = "job") {
    v <- x[[field]]
    if (is.null(v) || !length(v))
        return(NA_character_)
    v <- v[[1L]]
    if (is.numeric(v)) formatC(v, format = "f", digits = 0) else as.character(v)
}

.reg_time <- function(x) {
    x[!nzchar(x)] <- NA_character_
    as.POSIXct(
        sub("(\\.[0-9]+)?(Z|[+-]00:?00)$", "", x),
        format = "%Y-%m-%dT%H:%M:%S", tz = "UTC"
    )
}
