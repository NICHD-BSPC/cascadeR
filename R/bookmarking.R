bookmarkingUI <- function(id)  {
  bookmarkButton()
}

bookmarkingServer <- function(id,
                              selected_points,
                              current) {
  moduleServer(id, function(input, output, session) {
    root_session <- session$rootScope()
    setBookmarkExclude()

    # Used to hold reloaded inputs that
    restore_storage <- reactiveValues(inputs = NULL,
                                      values = NULL,
                                      stage = NULL)

    onBookmark(function(state) {
      session$setBookmarkExclude(reactiveValuesToList(input))
      state$values$selected_points$bc <- selected_points$bc
      state$values$current$proj <- current$proj
      state$values$current$analysis <- current$analysis
    }, session = root_session)

    onBookmarked(updateQueryString, session = root_session)

    onRestore(function(state) {
      restore_storage <- reactiveValuesToList(input)
    }, session = root_session)

    onRestored(function(state) {
      selected_points$bc <- state$values$selected_points$bc
      current$proj <- state$values$proj
      current$analysis <- state$values$analysis
      restore_storage$stage = 'load_data'
    }, session = root_session)

    observeEvent((restore_storage$stage == 'load_data'), {
    session$sendInputMessage('load_do', list(value = 1))
    })
  })
}
