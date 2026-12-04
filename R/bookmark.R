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

    pending_save <- reactiveVal(NULL)

    # Bumped after each save so the bookmark table refreshes
    bookmarks_tick <- reactiveVal(0)

    # Holds bookmark data until access is verified
    pending_restore <- reactiveVal(NULL)

    # Is populated as an effect of the access check. Needed to set the project
    # and analysis inputs before triggering the dataset load
    restore_target_dataset <- reactiveVal(NULL)

    # Stores information saved in bookmark
    bookmark_data <- reactiveValues(
      input = NULL,
      points = NULL,
      genes = NULL,
      filters = NULL,
      location = NULL
    )

    # Holds contextual values that are
    # needed for bookmarking to know its state.config()$server$bookmarking$save_dir
    ctx <- reactiveValues(
      flush_number = NULL,
      reapply_round = NULL
    )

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

    # Starts the bookmarking save process, disabling the native machanism to save inputs
    # for complete control over when and how the data is loaded back in.
    observeEvent(input$bookmark_do, {
      showModal(bookmark_name_modal(session, current_bookmark()$label))
    })

    observeEvent(input$confirm_bookmark, {
      req(current$proj, current$path)

      label_validation <- validate_new_bookmark_label(input$bookmark_name,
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

      exclusion_list <- c(
        'gene.to.plot',
        'bookmark_probe_response',
        'proj',
        'analysis',
        'load_do'
      )
      all_input <- reactiveValuesToList(root_input, all.names = TRUE)
      bookmark_input <- startsWith(names(all_input), session$ns(''))
      cleaned_input <- all_input[
        !names(all_input) %in%
          c(
            exclusion_list,
            names(all_input)[bookmark_input]
          )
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
          created_by = username() %||% 'Unknown'
        )
      )

      # Overwrites replace values.rds in place so the bookmark keeps its id and URL
      dir <- label_validation$overwrite_dir
      if (is.null(dir)) {
        setBookmarkExclude(
          names(all_input),
          session = root_session
        )
        pending_save(values)
        root_session$doBookmark()
      } else {
        existing <- read_bookmark_values(dir)
        values$metadata$created_by <- existing$metadata$created_by %||% 'Unknown'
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

    # state$dir is the bookmark folder, named for its id
    onRestore(
      function(state) {
        pending_restore(list(
          values = state$values,
          id = if (!is.null(state$dir)) basename(state$dir)
        ))
      },
      session = root_session
    )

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
      bookmark_data$input <- values$input
      bookmark_data$genes <- values$genes
      bookmark_data$points <- values$points
      bookmark_data$filters <- values$filters
      bookmark_data$location <- values$location

      # Dropdowns already on this dataset (table load): updating them
      # wouldn't fire an input event, so start the load directly
      target <- list(proj = proj, path = path)
      if (identical(root_input$analysis, path)) {
        begin_restore_load(target)
      } else {
        restore_target_dataset(target)
        updateSelectizeInput(root_session, 'proj', selected = proj)
      }
    }

    begin_restore_load <- function(target) {
      # Skips reloading when the bookmarked dataset is already the loaded one
      if (!identical(current$proj, target$proj) || !identical(current$path, target$path)) {
        load_data_trigger(load_data_trigger() + 1)
      }

      ctx$reapply_round <- 0
      ctx$flush_number <- 0
      send_restore_probe(root_session, ctx$flush_number)
    }

    # Waits for assay_list to populate before restoring a bookmark from the URL
    observeEvent(assay_list$l, {
      pending <- pending_restore()
      req(!is.null(pending))
      pending_restore(NULL)
      start_bookmark_restore(pending$values, pending$id)
    })

    observeEvent(
      root_input$proj,
      {
        target <- restore_target_dataset()
        req(target, identical(root_input$proj, target$proj))
        updateSelectizeInput(root_session, 'analysis', selected = target$path)
      },
      # Ensures proj is fully updated before this observer runs
      priority = -1
    )

    observeEvent(root_input$analysis, {
      target <- restore_target_dataset()
      req(target, identical(root_input$analysis, target$path))
      restore_target_dataset(NULL)
      begin_restore_load(target)
    })

    # Waits for the browser to finish rendering its frame and triggers another
    # round of reapplying inputs until the desired number of reapplies is met.
    observeEvent(root_input$bookmark_probe_response, {
      req(!is.null(ctx$flush_number))
      ctx$flush_number <- ctx$flush_number + 1
      if (ctx$flush_number %% 2 == 0) {
        apply_restored_input(bookmark_data$input, root_session)
        ctx$reapply_round <- ctx$reapply_round + 1
      }
      if (ctx$reapply_round < config()$server$bookmarking$input_reapplies) {
        send_restore_probe(root_session, ctx$flush_number)
      } else {
        # End step of bookmarking restore
        updateSelectizeInput(
          root_session,
          'gene.to.plot',
          choices = gene_choices(),
          selected = bookmark_data$genes %||% character(0),
          server = TRUE
        )
        selected_points$bc <- bookmark_data$points %||% list()
        subset_list$restore(
          bookmark_data$filters$active,
          bookmark_data$filters$saved
        )
        ctx$reapply_round <- NULL
        ctx$flush_number <- NULL
      }
    })

    observeEvent(current$path, {
      req(current$proj)
      current_bookmarks_dir <- get_bookmarks_path(
        current$proj,
        current$path,
        config()$server$bookmarking$save_dir
      )
      shinyOptions(
        save.interface = function(id, callback) {
          dir <- file.path(current_bookmarks_dir, id)
          dir.create(dir, recursive = TRUE, showWarnings = FALSE)
          callback(dir)
        }
      )
    })

    # Bookmark folder for the dataset picked in the dropdowns
    bookmarks_dir <- reactive({
      req(
        root_input$proj,
        root_input$analysis,
        root_input$analysis != 'choose one'
      )
      req(get_bookmarks_path(root_input$proj, root_input$analysis, config()$server$bookmarking$save_dir))
    })

    # One row per readable bookmark in the dropdown-selected dataset
    bookmarks_df <- reactive({
      bookmarks_tick()
      list_bookmarks(bookmarks_dir())
    })

    # Same, for the loaded dataset. Shown in the save modal.
    current_bookmarks_df <- reactive({
      req(current$proj, current$path)
      bookmarks_tick()
      list_bookmarks(req(get_bookmarks_path(
        current$proj,
        current$path,
        config()$server$bookmarking$save_dir
      )))
    })

    output$bookmark_desc <- renderDT({
      bookmarks_datatable(
        bookmarks_df(),
        current_bookmark()$id,
        'Existing bookmarks for analysis'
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
        updateTextInput(session, 'bookmark_name', value = df$label[row])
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
      file.path(bookmarks_dir(), id)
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

    observeEvent(input$bookmark_load, {
      dir <- selected_bookmark_dir()
      if (is.null(dir)) {
        showNotification(
          'No bookmark selected! Click a bookmark in the table, then click "Load".',
          type = 'warning'
        )
        return()
      }
      # Ignores clicks while a restore is already running
      req(is.null(restore_target_dataset()), is.null(ctx$flush_number))

      updateQueryString(paste0('?_state_id_=', basename(dir)), mode = 'push')
      start_bookmark_restore(read_bookmark_values(dir), basename(dir))
    })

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

    list(
      load_data_trigger = load_data_trigger,
      loaded_bookmark_label = reactive(current_bookmark()$label)
    )
  })
}

bookmarkingDescUI <- function(id) {
  ns <- NS(id)
  conditionalPanel('output.has_bookmarks', ns = ns,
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
bookmarkingButtonUI <- function(id) {
  ns <- NS(id)
  actionButton(ns('bookmark_do'), "Bookmark")
}

bookmark_name_modal <- function(session, loaded_bookmark = NULL) {
  modalDialog(
    title = 'Save current view',
    textInput(
        session$ns('bookmark_name'),
        'Bookmark label',
        value = loaded_bookmark,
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

