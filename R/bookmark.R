bookmarkingUI <- function(id) {
  ns <- NS(id)
  actionButton(ns('bookmark_do'), "Bookmark")
}

bookmarkingServer <- function(
  id,
  config,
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
      metadata = NULL
    )

    # Holds contextual values that are
    # needed for bookmarking to know its state.config()$server$bookmarking$save_dir
    ctx <- reactiveValues(
      flush_number = NULL,
      reapply_round = NULL
    )

    # Is passed to the main app to act as a signal to load the data
    load_data_trigger <- reactiveVal(0)

    # Starts the bookmarking save process, disabling the native machanism to save inputs
    # for complete control over when and how the data is loaded back in.
    observeEvent(input$bookmark_do, {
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

      setBookmarkExclude(
        names(all_input),
        session = root_session
      )

      pending_save(list(
        input = cleaned_input
      ))

      root_session$doBookmark()
    })

    # Since the native input saving is not running, inputs and other data
    # must be saved manually. The bookmarking will save everyhting in values to
    # a values.rds file in the bookmark save dir.
    onBookmark(
      function(state) {
        state$values$input <- pending_save()$input
        state$values$genes <- root_input$gene.to.plot
        state$values$points <- selected_points$bc
        state$values$filters$active <- subset_list$applied_filters()
        state$values$filters$saved <- subset_list$saved_filters()
        state$values$metadata$proj <- current$proj
        state$values$metadata$analysis <- current$analysis
        state$values$metadata$path <- current$path
      },
      session = root_session
    )

    onBookmarked(
      function(url) {
        updateQueryString(url)
      },
      session = root_session
    )

    onRestore(
      function(state) {
        pending_restore(state$values)
      },
      session = root_session
    )

    # Waits for assay_list to populate, then checks what the user is trying to load
    # against it and kicks off the restore chain
    observeEvent(assay_list$l, {
      values <- pending_restore()
      req(!is.null(values))
      pending_restore(NULL)

      # Gets project name from assay_list and ensures that the user has access to the
      # dataset at the same time
      path <- values$metadata$path
      proj <- NULL
      if (is.character(path)) {
        for (p in names(assay_list$l)) {
          if (path %in% assay_list$l[[p]]) {
            proj <- p
            break
          }
        }
      }
      if (is.null(proj)) {
        showNotification(
          'Could not load dataset for this bookmark. Make sure it still exists and you have access.',
          type = 'warning'
        )
        return()
      }

      # Restore proceeds
      bookmark_data$input <- values$input
      bookmark_data$genes <- values$genes
      bookmark_data$points <- values$points
      bookmark_data$filters <- values$filters
      bookmark_data$metadata <- values$metadata
      restore_target_dataset(list(proj = proj, path = path))
      updateSelectizeInput(root_session, 'proj', selected = proj)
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

      load_data_trigger(load_data_trigger() + 1)

      ctx$reapply_round <- 0
      ctx$flush_number <- 0
      send_restore_probe(root_session, ctx$flush_number)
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
          selected = bookmark_data$genes,
          server = TRUE
        )
        selected_points$bc <- bookmark_data$points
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
        basename(current$path),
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

    list(
      load_data_trigger = load_data_trigger
    )
  })
}
