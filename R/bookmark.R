bookmarkingUI <- function(id)  {
  ns <- NS(id)
  actionButton(ns('bookmark_do'), "Bookmark")
}

bookmarkingServer <- function(id,
                              selected_points,
                              current,
                              root_input,
                              assay_list,
                              gene.to.plot,
                              config
                              ) {
  moduleServer(id, function(input, output, session) {
    root_session <- session$rootScope()

    pending_save <- reactiveVal(NULL)

    # Stores information saved in bookmark
    bookmark_data <- reactiveValues(input = NULL,
                                    points = NULL,
                                    genes = NULL,
                                    metadata = NULL
                                    )

    # Holds contextual values that are needed for bookmarking to know its state.
    ctx <- reactiveValues(
      flush_number = NULL,
      reapply_round = NULL
    )

    # Starts the bookmarking save process, disabling the native machanism to save inputs
    # for complete control over when and how the data is loaded back in.
    observeEvent(input$bookmark_do, {
      exclusion_list <- c('gene.to.plot', 'bookmark_probe_response')
      all_input <- reactiveValuesToList(root_input, all.names = TRUE)
      bookmark_input <- startsWith(names(all_input), session$ns(''))
      cleaned_input <- all_input[
          !names(all_input) %in% c(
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
    onBookmark(function(state) {
      state$values$input <- pending_save()$input
      state$values$points <- selected_points$bc
      state$values$metadata$proj <- current$proj
      state$values$metadata$analysis <- current$analysis
    }, session = root_session)

    onBookmarked(function(url) {
      updateQueryString(url)
    }, session = root_session)

    onRestore(function(state) {
      values <- state$values
      bookmark_data$input <- values$input
      bookmark_data$points <- values$points
      bookmark_data$metadata$proj <- values$metadata$proj
      bookmark_data$metadata$analysis <- values$metadata$analysis
    }, session = root_session)

    onRestored(function(state) {
      # TODO: Add data loading here



      ctx$reapply_round <- 0
      ctx$flush_number <- 0
      send_restore_probe(root_session, ctx$flush_number)

    }, session = root_session)


    # Waits for the browser to finish rendering its frame and triggers another
    # round of reapplying inputs until the desired number of reapplies is met.
    observeEvent(root_input$bookmark_probe_response, {
      ctx$flush_number <- ctx$flush_number + 1
      if (ctx$flush_number %% 2 == 0) {
        apply_restored_input(bookmark_data$input, root_session)
        ctx$reapply_round <- ctx$reapply_round + 1
      }
      if (ctx$reapply_round < config()$server$bookmarking$input_reapplies) {
        send_restore_probe(root_session, ctx$flush_number)

      } else {
        ctx$reapply_round <- NULL
        ctx$flush_number <- NULL
      }
    })

    })

}

