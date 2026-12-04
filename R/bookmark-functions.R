#' Sends saved input values to the client
#'
#' @param input Named list of saved inputs (values$input).
#' @param session The root session.
#'
#' @return Called for its side effect. Inputs missing from the page are ignored
#' by the client, which is why the probe rounds call this more than once.
#'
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

#' Asks the client to answer once the current flush has rendered
#'
#' Sends 'bookmark_restore_probe'; bookmarking.js replies by setting the root
#' input 'bookmark_probe_response'. Both names are fixed in that file.
#'
#' @param session The root session.
#' @param flush_number Round counter echoed back by the client.
#'
#' @return Called for its side effect.
#'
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

#' Finds the folder for a bookmark id under the bookmarks root
#'
#' @param id The unique id for a bookmark.
#' @param root The bookmarks root folder. Must be the root itself: the glob
#' depth matches the layout in get_analysis_bookmarks_dir().
#'
#' @return Gives the path to the requested bookmark directory, or `NULL`
#' when the id is invalid or no single matching bookmark is found.
#'
find_bookmark_dir <- function(id, root) {
  if (length(id) != 1 || is.na(id) || !grepl('^[A-Za-z0-9]+$', id)) {
    return(NULL)
  }

  # One '*' per level of root/lab/project/<bookmark key>/<id>
  matches <- Sys.glob(file.path(root, '*', '*', '*', id))

  if (length(matches) == 1) matches[[1]] else NULL
}

#' Builds the shareable URL that restores a bookmark
#'
#' @param client_data The session's `clientData`, or any list with url_protocol,
#' url_hostname, url_port and url_pathname.
#' @param id The unique id for a bookmark.
#'
#' @return A URL string ending in `?_state_id_=<id>`.
#'
bookmark_url <- function(client_data, id) {
  paste0(
    client_data$url_protocol, '//', client_data$url_hostname,
    if (nzchar(client_data$url_port)) paste0(':', client_data$url_port),
    client_data$url_pathname, '?_state_id_=', id
  )
}

#' Builds the bookmark key for an analysis file
#'
#' The key is <parent folder>__<file name> and is the on-disk folder name under
#' bookmarks_root/lab/project, so changing the format orphans existing
#' bookmarks. Staged and released copies of an analysis share a key.
#'
#' @param path Full path to the analysis file.
#'
#' @return The key string.
#'
get_bookmark_key <- function(path) {
  paste0(basename(dirname(path)), '__', basename(path))
}

#' Builds the analysis bookmark folder path, which holds an analysis's bookmarks
#'
#' Bookmarks are stored as bookmarks_root/lab/project/<bookmark key>/<id>.
#' find_bookmark_dir() and the save.interface in bookmarkingServer depend on
#' this layout; change them together.
#'
#' @param lab_project A string containing lab/project, such as current$proj
#' @param analysis_path Full path to the analysis file, such as current$path.
#' Not the basename: its parent folder is part of the bookmark key.
#' @param bookmarks_root The bookmarks root folder
#'
#' @return bookmarks_root/lab/project/<bookmark key>, or NULL if lab_project
#' isn't in lab/project form.
#'
get_analysis_bookmarks_dir <- function(lab_project, analysis_path, bookmarks_root) {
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

#' Lists the saved bookmarks in a folder
#'
#' @param dir An analysis bookmark folder (bookmarks_root/lab/project/analysis).
#'
#' @return A data.table with the id (folder name) and metadata columns of each
#' readable bookmark; zero rows, with the same columns, when there are none.
#'
list_bookmarks <- function(dir) {
  bookmarks <- rbindlist(
    lapply(list.dirs(dir, recursive = FALSE), function(d) {
      metadata <- read_bookmark_values(d)$metadata
      if (!is.null(metadata)) c(id = basename(d), metadata)
    }),
    fill = TRUE
  )

  if (nrow(bookmarks) == 0) {
    return(data.table::data.table(
      id = character(),
      label = character(),
      modified_at = character(),
      created_by = character()
    ))
  }
  bookmarks
}

#' Writes the stored values for a bookmark, replacing any existing values.rds
#'
#' @param dir The bookmark folder named for the unique bookmark ID.
#' @param values Named list of values to store.
#'
#' @return TRUE if the file was written, FALSE otherwise.
#'
write_bookmark_values <- function(dir, values) {
  tryCatch({
    # Shiny stores values.rds as an environment, so match that format
    saveRDS(
      list2env(values, envir = new.env(parent = emptyenv())),
      file.path(dir, 'values.rds')
    )
    TRUE
  }, error = function(e) FALSE)
}

#' Deletes a bookmark folder and everything in it
#'
#' @param dir The bookmark folder named for the unique bookmark ID.
#'
#' @return TRUE if the folder existed and was removed, FALSE otherwise.
#'
delete_bookmark <- function(dir) {
  dir.exists(dir) && unlink(dir, recursive = TRUE) == 0
}

#' Can a user overwrite or delete a bookmark?
#'
#' @param created_by Username stored in the bookmark metadata.
#' @param username Username of who wants to modify the bookmark.
#' @param is_admin boolean is the user an admin?
#'
#' @return TRUE for admins or the bookmark's creator, FALSE otherwise.
#'
can_modify_bookmark <- function(created_by, username, is_admin) {
  isTRUE(is_admin) ||
    (is.character(username) && length(username) == 1 && nzchar(username) &&
       identical(created_by, username))
}

#' Which root inputs are left out of values$input
#'
#' Filters the module's own saved copy of the inputs, not Shiny's native
#' bookmark (that excludes everything; see confirm_bookmark).
#'
#' @param input_names Names of the root inputs, with all.names = TRUE.
#' @param own_prefix Namespace prefix of the bookmarking module, such as
#' session$ns('').
#'
#' @return Logical vector, TRUE for inputs left out of values$input.
#'
is_excluded_bookmark_input <- function(input_names, own_prefix) {
  exact <- c(
    # Restored separately: genes need server-side choices, proj/analysis go
    # through the dropdown chain, load_do would trigger a second load
    'gene.to.plot',
    'proj',
    'analysis',
    'load_do',
    # Only meaningful to the current session
    'bookmark_probe_response',
    'shinymanager_where'
  )

  # Whole modules. 'settings-' is the id of the admin settings module in
  # app.R; keep the two in sync.
  prefixes <- c(own_prefix, 'settings-')

  by_prefix <- Reduce(
    `|`,
    lapply(prefixes, function(p) startsWith(input_names, p)),
    FALSE
  )

  input_names %in% exact | by_prefix
}


##### Labels #####

#' Validates a label for a new bookmark
#'
#' @param label The proposed bookmark label.
#' @param lab_project A string containing lab/project, such as current$proj.
#' @param analysis_path Full path to the analysis file, such as current$path
#' (not current$analysis, which is the display label).
#' @param bookmarks_root The root bookmark storage directory.
#' @param username username of whoe wants to modify a bookmark.
#' @param is_admin boolean is the user an admin?
#' @param overwrite boolean overwrite existing bookmark?
#'
#' @return A list containing the validation result, cleaned label, a message,
#' and overwrite_dir (the existing bookmark folder) when overwriting.
#'
validate_new_bookmark_label <- function(
  label,
  lab_project,
  analysis_path,
  bookmarks_root,
  username,
  is_admin,
  overwrite=FALSE
) {
  # Trim and collapse whitespace; case is kept for display
  label <- gsub('[[:space:]]+', ' ', trimws(label %||% ''))

  if (!nzchar(label)) {
    return(list(
      valid = FALSE,
      label = label,
      message = 'Enter a bookmark label.'
    ))
  }

  analysis_bookmarks_dir <- get_analysis_bookmarks_dir(
    lab_project,
    analysis_path,
    bookmarks_root
  )

  if (is.null(analysis_bookmarks_dir)) {
    return(list(
      valid = FALSE,
      label = label,
      message = 'Unable to determine the bookmark location.'
    ))
  }

  existing_bookmark_dirs <- list.dirs(analysis_bookmarks_dir, recursive = FALSE)
  existing_bookmarks <- lapply(existing_bookmark_dirs,
                               function(d) read_bookmark_values(d)$metadata)
  names(existing_bookmarks) <- basename(existing_bookmark_dirs)
  clean <- function(x) tolower(gsub('[[:space:]]+', ' ', trimws(x %||% '')))
  matches <- Filter(function(m) identical(clean(m$label), clean(label)), existing_bookmarks)
  if (length(matches) > 0) {
    existing <- matches[[1]]
    existing_id <- names(matches)[1]
    if(!overwrite){
      return(list(
        valid = FALSE,
        label = label,
        message = paste(
          'Bookmark with that label already exists',
          'for this analysis! To overwrite set "Force overwrite?" to TRUE'
        )
      ))
    }
    if (!can_modify_bookmark(existing$created_by, username, is_admin)) {
      return(list(
        valid = FALSE, label = label,
        message = paste0('Bookmark: ',
          label,
          ' was made by: ',
          existing$created_by %||% 'Unknown',
          '. Only they or an admin can overwrite it.')
        )
      )
    }
    return(list(
      valid = TRUE,
      label = label,
      message = paste0(
        'Overwriting bookmark "', label, '"'
      ),
      overwrite_dir = file.path(analysis_bookmarks_dir, existing_id)
    ))

  }

  list(
    valid = TRUE,
    label = label,
    message = 'Bookmark label is valid...'
  )
}

