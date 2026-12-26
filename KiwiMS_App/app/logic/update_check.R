# app/logic/update_check.R

# Whether a newer KiwiMS is available, asked of GitHub once per page. The
# request runs beside the app: KiwiMS is one R process, and waiting for the
# answer held the page back for as long as it took - or, offline, for the
# whole timeout.

box::use(
  curl[curl_fetch_multi, multi_run, new_handle, new_pool],
  htmltools[htmlEscape],
  later[later],
)

version_url <- paste0(
  "https://raw.githubusercontent.com/infinity-a11y/KiwiMS/master/",
  "KiwiMS_App/resources/version.txt"
)
release_url <- "https://github.com/infinity-a11y/KiwiMS/releases/latest"

# parse_remote_version(): The version in the text of a version.txt ----
# NULL unless there is one: a proxy or a hotel network answers with a login
# page of its own.
#' @export
parse_remote_version <- function(text) {
  line <- grep("^\\s*version\\s*=", strsplit(text, "\r?\n")[[1]], value = TRUE)
  version <- trimws(sub("^[^=]*=", "", line[1]))
  if (is.na(version) || !grepl("^\\d+(\\.\\d+)+[A-Za-z0-9.-]*$", version)) {
    return(NULL)
  }
  version
}

# fetch_remote_version(): Call `done` with the latest version, or NULL ----
# Returns at once. `done` gets NULL when the lookup fails, whatever the reason.
# The timeout is generous, as nothing waits for it and it runs on while R is
# busy: with 5 s, building the page alone was enough to miss the answer.
#' @export
fetch_remote_version <- function(done, url = version_url, timeout = 60) {
  pool <- new_pool()
  version <- NULL
  curl_fetch_multi(
    url,
    done = function(res) {
      if (res$status_code == 200) {
        version <<- tryCatch(
          parse_remote_version(rawToChar(res$content)),
          error = function(e) NULL
        )
      }
    },
    fail = function(msg) message("Update check failed: ", msg),
    pool = pool,
    handle = new_handle(timeout = timeout, connecttimeout = timeout)
  )
  poll <- function() {
    pending <- tryCatch(
      multi_run(timeout = 0, pool = pool)$pending,
      error = function(e) 0
    )
    if (pending > 0) later(poll, 0.2) else done(version)
  }
  later(poll, 0)
  invisible(NULL)
}

# update_state(): What the version button and its dialog say ----
# `remote` is NULL while the latest version is not known. That is no update:
# only a version that was read and differs is one, and not when it is an
# earlier release (a pre-release or development copy). A suffix (-1, -rc1) has
# no fixed order, so it is not compared.
#' @export
update_state <- function(local, remote = NULL) {
  release <- function(version) sub("[^0-9.].*$", "", version)
  if (is.null(remote)) {
    list(
      message = "The latest version could not be looked up",
      hint = "KiwiMS could not reach GitHub. See the release page:",
      link = release_url,
      icon = "circle-info",
      label = "Version"
    )
  } else if (
    identical(local, remote) ||
      utils::compareVersion(release(remote), release(local)) < 0
  ) {
    list(
      message = "KiwiMS is up-to-date",
      hint = "No action needed.",
      link = release_url,
      icon = "circle-info",
      label = "Version"
    )
  } else {
    list(
      message = "Update available",
      # Shown as HTML
      hint = paste0(
        "Download the latest version <strong>",
        htmlEscape(remote),
        "</strong> from the release page:"
      ),
      link = release_url,
      icon = "circle-exclamation",
      label = "Update"
    )
  }
}
