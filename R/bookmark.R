bookmarkingUI <- function(id)  {
  actionButton('bookmark_do', "Bookmark")
}

bookmarkingServer <- function(id,
                              selected_points,
                              current,
                              root_input,
                              assay_list) {
  moduleServer(id, function(input, output, session) {
    root_session <- session$rootScope()


    restore_storage <- reactiveValues(input = NULL,
                                      points = NULL,
                                      proj = NULL,
                                      analysis = NULL)

    observeEvent(input$bookmark_do, function(x){
      all_inputs <- reactiveValuesToList(root_input, all.names = TRUE)
      bookmark_inputs <- startsWith(names(all_inputs), session$ns(''))

      setBookmarkExclude(
        names(all_inputs),
        session = root_session
      )
    })

    onBookmark(function(state) {
      state$values$input <- root_input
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
