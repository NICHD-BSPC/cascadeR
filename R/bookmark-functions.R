apply_restored_input <- function(input, session) {
  for (id in names(input)) {
    if (is.null(input[[id]])) {
      next
    }
    session$sendInputMessage(
      id,
      list(value = input[[id]])
    )
  }
}

send_restore_probe <- function(session, flush_number) {
  force(flush_number)
  session$onFlushed(
    function() {
      if (!session$isClosed()) {
        session$sendCustomMessage(
          'bookmark_restore_probe',
          list(flush_number = flush_number)
        )
      }
    },
    once = TRUE
  )
}

#' Searches recursively from the root to find the
#' directory for the bookmark id provided.
#'
#' @param id The unique id for a bookmark.
#' @param root The root directory to seach from. Can be used from
#' the bookmark root level or the project root level. But with a large
#' number of bookmarks a smaller search area will be better.
#'
#' @return Gives the path to the requested bookmark directory, or `NULL`
#' when the id is invalid or no single matching bookmark is found.
#'
find_bookmark_dir <- function(id, root) {
  if (length(id) != 1 || is.na(id) || !grepl('^[A-Za-z0-9]+$', id)) {
    return(NULL)
  }

  matches <- Sys.glob(file.path(root, '*', '*', '*', id))

  if (length(matches) == 1) matches[[1]] else NULL
}

get_bookmark_key <- function(path) {
  paste0(basename(dirname(path)), '__', basename(path))
}

#' Builds the bookmark folder path for an assay
#'
#' @param lab_project A string containing lab/project, such as current$proj
#' @param analysis_path The analysis file name such as basename(current$path)
#' @param bookmarks_root The bookmarks root folder
#'
#' @return bookmarks_root/lab/project/analysis, or NULL if lab_project isn't
#' in lab/project form.
#'
get_bookmarks_path <- function(lab_project, analysis_path, bookmarks_root) {
  lab_project_split <- strsplit(
    lab_project,
    .Platform$file.sep,
    fixed = TRUE
  )[[1]]

  if (length(lab_project_split) != 2) {
    message('Unexpected project path format: ', lab_project)
    return(NULL)
  }

  lab <- lab_project_split[1]
  project <- lab_project_split[2]

  file.path(
    bookmarks_root,
    lab,
    project,
    get_bookmark_key(analysis_path)
  )
}


#' Reads the stored values for a bookmark
#'
#' @param dir The bookmark folder named for the unique bookmark ID.
#'
#' @return The list saved in values.rds or NULL if it can't be read.
#'
read_bookmark_values <- function(dir) {
  if (is.null(dir)) {
    return(NULL)
  }
  values_file <- file.path(dir, 'values.rds')
  if (!file.exists(values_file)) {
    return(NULL)
  }
  tryCatch(readRDS(values_file), error = function(e) NULL)
}


