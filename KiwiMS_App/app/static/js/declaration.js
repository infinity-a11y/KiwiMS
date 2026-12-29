// Ctrl+S saves the declaration table in view, as its Save button does.
// The server gets an edit debounced by 500 ms (*_table_input in
// conversion_declaration.R) and only then checks the table, so a save right
// after typing waits for both. While the page is blocked it waits as well: the
// button cannot be clicked then either. What may be saved the server decides.
(function () {
  var SETTLE = 900;   // ms after the last edit until its check has started
  var STEP = 100;     // ms between two looks
  var changed = 0;
  var timer = null;

  $(document).on('shiny:inputchanged', function (e) {
    if (/-(proteins|compounds|samples)_table$/.test(e.name)) changed = Date.now();
  });

  function saveButton() {
    return Array.prototype.find.call(
      document.querySelectorAll(
        ['proteins', 'compounds', 'samples'].map(function (t) {
          return '[id$="conversion_main-confirm_' + t + '"]';
        }).join()
      ),
      function (el) { return el.getClientRects().length > 0; }
    );
  }

  // Takes over what is still being typed into a cell
  function finishEdit(button) {
    var table = document.getElementById(button.id.replace('confirm_', '') + '_table');
    var widget = table && HTMLWidgets.getInstance(table);
    var editor = widget && widget.hot && widget.hot.getActiveEditor();
    if (editor && editor.isOpened()) editor.finishEditing(false);
  }

  // Capture: before the table takes the key for a cell
  document.addEventListener('keydown', function (e) {
    if (!(e.ctrlKey || e.metaKey) || e.altKey || e.shiftKey ||
        (e.key !== 's' && e.key !== 'S')) return;
    var button = saveButton();
    if (!button) return;
    e.preventDefault();   // the browser would save the page
    e.stopPropagation();
    if (timer || document.querySelector('.modal.show')) return;

    finishEdit(button);
    var idle = 0;
    timer = setInterval(function () {
      var busy = document.documentElement.classList.contains('shiny-busy') ||
        document.getElementById('blocking-overlay').style.display === 'block' ||
        Date.now() - changed < SETTLE;
      idle = busy ? 0 : idle + 1;
      if (idle < 2 && button.isConnected) return;
      clearInterval(timer);
      timer = null;
      // Disabled when saved already, or when the hint names a problem; gone
      // from view when the tab was switched meanwhile
      if (saveButton() === button && !button.disabled) button.click();
    }, STEP);
  }, true);
})();
