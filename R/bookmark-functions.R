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
    }, once = TRUE
  )

}
