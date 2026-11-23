Shiny.addCustomMessageHandler(
  "bookmark_restore_probe",
  function(message) {
    window.requestAnimationFrame(function() {
      Shiny.setInputValue(
        'bookmark_probe_response',
        message,
        { priority: 'event'}
      );
    });
});
