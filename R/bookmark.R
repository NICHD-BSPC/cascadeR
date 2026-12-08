#' Bookmarking module
#'
#' UI & server for saving, listing, loading and deleting server-side bookmarks
#'
#' @param id Input id
#' @param config reactive list with config settings; uses server$bookmarking
#' @param settings reactive list returned by settingsServer; uses is_admin
#' @param username reactive with the current username
#' @param current reactiveValues for the loaded dataset: proj, analysis, path
#' @param root_input the app's root input; saved inputs are read from here
#' @param assay_list reactiveValues with 'l', the project -> analysis paths list
#' @param selected_points reactiveValues with 'bc', the selected points
#' @param gene_choices reactive vector with all genes present in object
#' @param subset_list list returned by subsetServer (applied_filters,
#'        saved_filters, restore)
#'
#' @returns
#' UI returns the bookmark button or the bookmarks table.
#' Server returns a list with 'load_data_trigger' (reactiveVal bumped to load
#' a bookmark's dataset) and 'current_bookmark_label' (reactive).
#'
#' @examplesIf interactive()
#' ui <- function(request) {
#'   shiny::fluidPage(
#'     bookmarkingButtonUI("bookmarking"),
#'     bookmarkingDescUI("bookmarking")
#'   )
#' }
#'
#' server <- function(input, output, session) {
#'   bookmarkingServer(
#'     "bookmarking",
#'     config = shiny::reactive({ get_config() }),
#'     settings = shiny::reactive({ list(is_admin = FALSE) }),
#'     username = shiny::reactive({ "user" }),
#'     current = shiny::reactiveValues(proj = NULL, analysis = NULL, path = NULL),
#'     root_input = input,
#'     assay_list = shiny::reactiveValues(l = NULL),
#'     selected_points = shiny::reactiveValues(bc = list()),
#'     gene_choices = shiny::reactive({ character(0) }),
#'     subset_list = list(
#'       applied_filters = shiny::reactive({ list() }),
#'       saved_filters = shiny::reactive({ list() }),
#'       restore = function(active, saved) NULL
#'     )
#'   )
#' }
#'
#' # Restoring from a URL also needs shinyOptions(load.interface = ...), see app.R
#' shiny::shinyApp(ui, server, enableBookmarking = "server")
#'
#' @name bookmarkmod
#' @rdname bookmarkmod
#'
NULL

#' @rdname bookmarkmod
bookmarkingServer <- function(
  id,
  config,
  settings,
  username,
  current,
  root_input,
  assay_list,
  selected_points,
  gene_choices,
  subset_list
) {
  moduleServer(id, function(input, output, session) {
    root_session <- session$rootScope()

    ########## Set up reactiveVal tracking vars ############

    # Holds the information needed for a bookmark on the save side
    pending_save <- reactiveVal(NULL)

    # Bumped after each save so the bookmark table refreshes
    bookmarks_tick <- reactiveVal(0)

    # State of the restore in progress; NULL when idle. Fields:
    #   id, values     bookmark id and the list read from values.rds
    #   target         list(proj, path); only set while waiting for the
    #                  project/analysis dropdowns to switch datasets
    #   flush_number,  only set once the probe rounds that re-apply the
    #   reapply_round  saved inputs are running
    # Neither target nor the counters set = waiting for assay_list (URL restore).
    restore <- reactiveVal(NULL)

    # Is passed to the main app to act as a signal to load the data
    load_data_trigger <- reactiveVal(0)

    # Last bookmark saved, overwritten or restored: list(id, label, proj, path)
    loaded_bookmark <- reactiveVal(NULL)

    # The last bookmark saved, overwritten or restored, but only while its
    # dataset is still the one loaded
    current_bookmark <- reactive({
      bookmark <- loaded_bookmark()
      if (is.null(bookmark)) return(NULL)

      same_dataset <- identical(bookmark$proj, current$proj) &&
        identical(bookmark$path, current$path)

      if (same_dataset) bookmark else NULL
    })


    ####### SAVE #######

    observeEvent(input$bookmark_do, {
      showModal(bookmark_label_modal(session, current_bookmark()$label))
    })

    observeEvent(input$confirm_bookmark, {
      req(current$proj, current$path)

      label_validation <- validate_new_bookmark_label(input$bookmark_label,
                                        current$proj,
                                        current$path,
                                        config()$server$bookmarking$save_dir,
                                        username(),
                                        settings()$is_admin,
                                        as.logical(input$overwrite)
                                        )

      if (!label_validation$valid) {
        showNotification(
          label_validation$message,
          type = 'error'
        )
        return()
      } else {
        showNotification(
          label_validation$message
        )
      }


      removeModal()

      all_input <- reactiveValuesToList(root_input, all.names = TRUE)
      cleaned_input <- all_input[
        !is_excluded_bookmark_input(names(all_input), session$ns(''))
      ]

      values <- list(
        input = cleaned_input,
        genes = root_input$gene.to.plot,
        points = selected_points$bc,
        filters = list(
          active = subset_list$applied_filters(),
          saved = subset_list$saved_filters()
        ),
        location = list(
          proj = current$proj,
          analysis = current$analysis,
          path = current$path
        ),
        metadata = list(
          label = label_validation$label,
          modified_at = format(Sys.time(), "%y-%m-%d, %H:%M"),
          created_by = username()
        )
      )

      # Overwrites replace values.rds in place so the bookmark keeps its id and URL
      dir <- label_validation$overwrite_dir
      if (is.null(dir)) {
        # Excludes every input so Shiny's native input.rds stays empty.
        # Inputs are saved in values$input instead and re-applied by the probe
        # rounds after the dataset loads
        setBookmarkExclude(
          names(all_input),
          session = root_session
        )
        pending_save(values)
        root_session$doBookmark()
      } else {
        existing <- read_bookmark_values(dir)
        values$metadata$created_by <- existing$metadata$created_by
        if (is.null(existing) || !write_bookmark_values(dir, values)) {
          showNotification('Could not overwrite the bookmark.', type = 'error')
          return()
        }
        showNotification(paste0('Bookmark "', label_validation$label, '" overwritten.'))
        loaded_bookmark(list(
          id = basename(dir),
          label = label_validation$label,
          proj = current$proj,
          path = current$path
        ))
        showModal(bookmark_url_modal(bookmark_url(session$clientData, basename(dir))))
      }

      bookmarks_tick(bookmarks_tick() + 1)
    })

    # Since the native input saving is not running, the values built in
    # confirm_bookmark are copied into state$values, which Shiny writes to
    # values.rds in the bookmark save dir.
    onBookmark(
      function(state) list2env(pending_save(), envir = state$values),
      session = root_session
    )

    onBookmarked(
      function(url) {
        updateQueryString(url)
        saved <- isolate(pending_save())
        loaded_bookmark(list(
          id = parseQueryString(sub('^[^?]*', '', url))[['_state_id_']],
          label = saved$metadata$label,
          proj = saved$location$proj,
          path = saved$location$path
        ))
        showModal(bookmark_url_modal(
          isolate(bookmark_url(session$clientData, loaded_bookmark()$id))
        ))
      },
      session = root_session
    )

    ######## RESTORE #########

    observeEvent(input$bookmark_load, {
      dir <- selected_bookmark_dir()
      if (is.null(dir)) {
        showNotification(
          'No bookmark selected',
          type = 'warning'
        )
        return()
      }
      # Ignores clicks while a restore is already running
      req(is.null(restore()$target), is.null(restore()$flush_number))

      updateQueryString(paste0('?_state_id_=', basename(dir)), mode = 'push')
      start_bookmark_restore(read_bookmark_values(dir), basename(dir))
    })

    # Restore, URL entry: keeps the saved values until assay_list is available.
    # state$dir is the bookmark folder, named for its id
    onRestore(
      function(state) {
        restore(list(
          values = state$values,
          id = if (!is.null(state$dir)) basename(state$dir)
        ))
      },
      session = root_session
    )

    # Waits for assay_list to populate before restoring a bookmark from the URL
    observeEvent(assay_list$l, {
      r <- restore()
      # Still waiting if no target or probe counters are set yet
      req(!is.null(r), is.null(r$target), is.null(r$flush_number))
      start_bookmark_restore(r$values, r$id)
    })

    # Single entry point for restores from a URL or the bookmarks table. Checks
    # what the user is trying to load against assay_list and kicks off the restore chain
    start_bookmark_restore <- function(values, id) {
      # Gets project name from assay_list and ensures that the user has access to the
      # dataset at the same time
      path <- values$location$path
      proj <- values$location$proj
      matched <- character(0)
      if (is.character(path) && is.character(proj) && proj %in% names(assay_list$l)) {
        candidates <- unname(assay_list$l[[proj]])
        # Matches by key so a bookmark still finds its analysis after the path
        # changes (e.g. promoted out of staging). The exact path breaks ties
        # between staged and released copies, which share a key.
        matched <- candidates[
          get_bookmark_key(candidates) == get_bookmark_key(path)
        ]
        if (path %in% matched) matched <- path
      }

      if (length(matched) != 1) {
        showNotification(
          'Could not load dataset for this bookmark. Make sure it still exists and you have access.',
          type = 'warning'
        )
        restore(NULL)
        return()
      }

      path <- matched
      loaded_bookmark(list(
        id = id,
        label = values$metadata$label,
        proj = proj,
        path = path
      ))

      # Restore proceeds
      restore(list(id = id, values = values))

      # Dropdowns already on this dataset (table load): updating them
      # wouldn't fire an input event, so start the load directly
      target <- list(proj = proj, path = path)
      if (identical(root_input$analysis, path)) {
        begin_restore_loop(target)
      } else {
        restore(list(id = id, values = values, target = target))
        updateSelectizeInput(root_session, 'proj', selected = proj)
      }
    }

    # Restore, load: loads the dataset if needed, then starts the probe rounds
    begin_restore_loop <- function(target) {
      # Skips reloading when the bookmarked dataset is already the loaded one
      if (!identical(current$proj, target$proj) || !identical(current$path, target$path)) {
        load_data_trigger(load_data_trigger() + 1)
      }

      r <- restore()
      r$target <- NULL # dropdowns are in sync now (a no-op if never set)
      r$flush_number <- 0
      r$reapply_round <- 0
      restore(r)
      send_restore_probe(root_session, 0)
    }

    # Restore, sets the analysis
    observeEvent(
      root_input$proj,
      {
        target <- restore()$target
        req(target, identical(root_input$proj, target$proj))
        updateSelectizeInput(root_session, 'analysis', selected = target$path)
      },
      # Ensures proj is fully updated before this observer runs
      priority = -1
    )

    observeEvent(root_input$analysis, {
      target <- restore()$target
      req(target, identical(root_input$analysis, target$path))
      begin_restore_loop(target)
    })

    # Re-applies the saved inputs over several rounds, since nested options
    # only appear after the inputs they depend on are set. Odd rounds apply
    # nothing so that newly revealed UI can render before the next apply.
    # input_reapplies (config) caps the rounds, so raise it for deeper nesting.
    observeEvent(root_input$bookmark_probe_response, {
      r <- restore()
      req(!is.null(r$flush_number))
      flush_number <- r$flush_number + 1
      reapply_round <- r$reapply_round
      if (flush_number %% 2 == 0) {
        apply_restored_input(r$values$input, root_session)
        reapply_round <- reapply_round + 1
      }
      if (reapply_round < config()$server$bookmarking$input_reapplies) {
        r$flush_number <- flush_number
        r$reapply_round <- reapply_round
        restore(r)
        send_restore_probe(root_session, flush_number)
      } else {
        # End step of bookmarking restore
        updateSelectizeInput(
          root_session,
          'gene.to.plot',
          choices = gene_choices(),
          selected = r$values$genes %||% character(0),
          server = TRUE
        )
        selected_points$bc <- r$values$points %||% list()
        # Triggers the final plot refresh as a side effect
        subset_list$restore(
          r$values$filters$active,
          r$values$filters$saved
        )
        restore(NULL)
      }
    })

    # Saves new bookmarks under the loaded dataset's folder. Reset on each
    # dataset load because the folder depends on current$path; shinyOptions()
    # inside a session only affects that session.
    observeEvent(current$path, {
      req(current$proj)
      current_analysis_bookmarks_dir <- get_analysis_bookmarks_dir(
        current$proj,
        current$path,
        config()$server$bookmarking$save_dir
      )
      shinyOptions(
        save.interface = function(id, callback) {
          dir <- file.path(current_analysis_bookmarks_dir, id)
          dir.create(dir, recursive = TRUE, showWarnings = FALSE)
          callback(dir)
        }
      )
    })


    ######### DESCRIPTION TABLE ##########

    # Analysis bookmark folder for the dataset picked in the dropdowns
    analysis_bookmarks_dir <- reactive({
      req(
        root_input$proj,
        root_input$analysis,
        root_input$analysis != 'choose one'
      )
      req(get_analysis_bookmarks_dir(root_input$proj, root_input$analysis, config()$server$bookmarking$save_dir))
    })

    # One row per readable bookmark in the dropdown-selected dataset
    bookmarks_df <- reactive({
      bookmarks_tick()
      list_bookmarks(analysis_bookmarks_dir())
    })

    # Same, for the loaded dataset. Shown in the save modal.
    current_bookmarks_df <- reactive({
      req(current$proj, current$path)
      bookmarks_tick()
      list_bookmarks(req(get_analysis_bookmarks_dir(
        current$proj,
        current$path,
        config()$server$bookmarking$save_dir
      )))
    })

    output$bookmark_desc <- renderDT({
      bookmarks_datatable(
        bookmarks_df(),
        current_bookmark()$id,
        NULL
      )
    })

    output$save_bookmarks_desc <- renderDT({
      bookmarks_datatable(
        current_bookmarks_df(),
        current_bookmark()$id,
        'Existing bookmarks for loaded analysis'
      )
    })

    # Clicking an existing bookmark in the save modal copies its label, to
    # make overwriting easy
    observeEvent(input$save_bookmarks_desc_rows_selected, {
      row <- input$save_bookmarks_desc_rows_selected
      df <- current_bookmarks_df()
      if (length(row) == 1 && row <= nrow(df)) {
        updateTextInput(session, 'bookmark_label', value = df$label[row])
      }
    })

    # Row of bookmarks_df for the bookmark selected in the table, or NULL
    selected_bookmark <- reactive({
      row <- input$bookmark_desc_rows_selected
      df <- bookmarks_df()
      if (length(row) != 1 || row > nrow(df)) return(NULL)
      df[row, ]
    })

    # Bookmark folder for the row selected in the table, or NULL
    selected_bookmark_dir <- reactive({
      id <- selected_bookmark()$id
      if (is.null(id)) return(NULL)
      file.path(analysis_bookmarks_dir(), id)
    })

    # Flags read by the conditionalPanels in bookmarkingDescUI. They must stay
    # active while hidden, since they decide whether their own panel is shown.
    output$has_bookmarks <- reactive(nrow(bookmarks_df()) > 0)
    outputOptions(output, 'has_bookmarks', suspendWhenHidden = FALSE)

    # Only hides the Delete button; the bookmark_delete handler still checks
    # permission itself.
    output$can_modify_selected <- reactive({
      bookmark <- selected_bookmark()
      !is.null(bookmark) &&
        can_modify_bookmark(bookmark$created_by, username(), settings()$is_admin)
    })
    outputOptions(output, 'can_modify_selected', suspendWhenHidden = FALSE)

    observeEvent(input$bookmark_show_url, {
      dir <- selected_bookmark_dir()
      if (is.null(dir)) {
        showNotification(
          'No bookmark selected! Click a bookmark in the table, then click "Show URL".',
          type = 'warning'
        )
        return()
      }
      showModal(bookmark_url_modal(bookmark_url(session$clientData, basename(dir))))
    })

    # Bookmark folder that passed the permission check and awaits confirmation.
    # confirm_delete only acts on this, so the check can't be skipped.
    pending_delete <- reactiveVal(NULL)

    observeEvent(input$bookmark_delete, {
      dir <- selected_bookmark_dir()
      if (is.null(dir)) {
        showNotification(
          'No bookmark selected',
          type = 'warning'
        )
        return()
      }

      metadata <- read_bookmark_values(dir)$metadata
      if (!can_modify_bookmark(metadata$created_by, username(), settings()$is_admin)) {
        showNotification(
          paste0(
            'Bookmark "', metadata$label, '" was made by ',
            metadata$created_by %||% 'Unknown',
            '. Only they or an admin can delete it.'
          ),
          type = 'error'
        )
        return()
      }

      pending_delete(dir)
      showModal(bookmark_delete_modal(session, metadata$label))
    })

    observeEvent(input$confirm_delete, {
      dir <- pending_delete()
      req(dir)
      pending_delete(NULL)
      removeModal()

      if (!delete_bookmark(dir)) {
        showNotification('Unable to delete bookmark.', type = 'error')
        return()
      }

      # Drops the URL's bookmark id if it points at the deleted bookmark
      if (identical(getQueryString(root_session)[['_state_id_']], basename(dir))) {
        updateQueryString('?', mode = 'replace', session = root_session)
      }

      if (identical(loaded_bookmark()$id, basename(dir))) loaded_bookmark(NULL)
      bookmarks_tick(bookmarks_tick() + 1)
      showNotification('Bookmark deleted.')
    })

    helpButtonServer('bookmarking_help', size='l')

    list(
      load_data_trigger = load_data_trigger,
      current_bookmark_label = reactive(current_bookmark()$label)
    )
  })

}

# Table of saved bookmarks, hiding id. Preselects the row for selected_id and
# opens on the page holding it.
bookmarks_datatable <- function(df, selected_id, caption) {
  selected <- which(df$id %in% selected_id)

  datatable(
    df[, setdiff(names(df), 'id'), with = FALSE],
    selection = list(mode = 'single', selected = selected),
    caption = tags$caption(
      style = 'font-weight: bold; font-size: 15px;',
      caption
    ),
    options = list(
      dom = 'tp',
      displayStart = if (length(selected)) (selected - 1) %/% 10 * 10 else 0
    )
  )
}


#' @rdname bookmarkmod
bookmarkingDescUI <- function(id) {
  ns <- NS(id)
  conditionalPanel('output.has_bookmarks', ns = ns,
    hr(),
    fluidRow(
      column(11,
        span(
          "Bookmarks for selected analysis",
          style = "display: block; font-weight: bold; color: #AEA79F; font-size: 15px;"
        )
      ), # column
      column(1,
        helpButtonUI(ns('bookmarking_help'))
      ) # column
    ), # fluidRow
    DTOutput(ns('bookmark_desc')),
    br(),
    fluidRow(style = 'margin-bottom: 10px',
      column(8,
        actionButton(ns('bookmark_load'), 'Load', class = 'btn-primary'),
        actionButton(ns('bookmark_show_url'), 'Show URL', style = 'margin-left: 8px;')
      ),
      column(4, style = 'text-align: right;',
        conditionalPanel('output.can_modify_selected', ns = ns,
          actionButton(ns('bookmark_delete'), 'Delete')
        )
      )
    )
  )
}

#' @rdname bookmarkmod
bookmarkingButtonUI <- function(id) {
  ns <- NS(id)
  actionButton(
    ns('bookmark_do'),
    label = "Bookmark",
    class = 'btn-primary',
    style = 'margin-top: 20px;',
    icon = icon('bookmark')
  )
}

bookmark_label_modal <- function(session, label = NULL) {
  modalDialog(
    title = 'Save current view',
    textInput(
        session$ns('bookmark_label'),
        'Bookmark label',
        value = label,
        placeholder = 'Enter a descriptive label',
        width = '100%'
    ),
    DTOutput(session$ns('save_bookmarks_desc')),
    fluidRow(
      column(3,
        strong('Force overwrite?'),
        style='margin-top: 5px;'
      ), # column
      column(3,
        selectInput(
          session$ns('overwrite'),
          label=NULL,
          choices=c(FALSE, TRUE)
        ) # selectInput
      ) # column
    ), # fluidRow
    footer = tagList(
      modalButton('Cancel'),
      actionButton(
        session$ns('confirm_bookmark'),
        'Save Bookmark',
        class = 'btn-primary'
      )
    ),
    easyClose = TRUE,
    size = 'l'
  )
}

bookmark_delete_modal <- function(session, label) {
  modalDialog(
    title = 'Delete bookmark',
    paste0('Are you sure you want to delete the bookmark "', label, '"?'),
    footer = tagList(
      modalButton('Cancel'),
      actionButton(
        session$ns('confirm_delete'),
        'Delete Bookmark',
        class = 'btn-danger'
      )
    ),
    easyClose = TRUE
  )
}

bookmark_url_modal <- function(url) {
  modalDialog(
    fluidRow(
      column(12,
        'You can share this session using this URL:',
        br(), br(),
        strong(url),
        br(), br(),
        em('Note: This link will only work for users with access to the data.')
      ) # column
    ), # fluidRow
    title = 'Bookmark URL',
    easyClose = TRUE,
    size = 'l'
  )
}

