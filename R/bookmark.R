bookmarkingUI <- function(id)  {
  ns <- NS(id)
  actionButton(ns('bookmark_do'), "Bookmark")
}

bookmarkingServer <- function(id,
                              selected_points,
                              current,
                              root_input,
                              assay_list,
                              gene.to.plot) {
  moduleServer(id, function(input, output, session) {
    root_session <- session$rootScope()

    pending_save <- reactiveVal(NULL)

    restore_storage <- reactiveValues(input = NULL,
                                      points = NULL,
                                      proj = NULL,
                                      analysis = NULL)

    observeEvent(input$bookmark_do, {

      exclusion_list <- c('gene.to.plot')

      all_input <- reactiveValuesToList(root_input, all.names = TRUE)
      bookmark_input <- startsWith(names(all_input), session$ns(''))
      cleaned_input <- all_input[
          !names(all_input) %in% c(
            exclusion_list,
            names(bookmark_input))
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

    onBookmark(function(state) {
      state$values$input <- pending_save()$input
      state$values$points <- selected_points$bc
      state$values$proj <- current$proj
      state$values$analysis <- current$analysis
    }, session = root_session)

    onBookmarked(function(url) {
      updateQueryString(url)
    }, session = root_session)

    onRestore(function(state) {
      values <- state$values
      restore_storage$input <- values$input
      restore_storage$points <- values$points
      restore_storage$proj <- values$proj
      restore_storage$analysis <- values$analysis
    }, session = root_session)

    onRestored(function(state) {
    }, session = root_session)

    observeEvent((restore_storage$stage == 'load_data'), {
    })
  })
}


apply_restored_inputs <- function(inputs, session) {
  for (id in names(inputs)) {
    if (is.null(inputs[[id]])) {
      next
    }
    session$sendInputMessage(
      id,
      list(value = inputs[[id]])
    )
  }
}
