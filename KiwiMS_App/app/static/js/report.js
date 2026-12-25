// Report dialog and the "Include in report" toggles of the card headers.
// Server side: app/logic/report.R.
(function () {
  function mark(el, on) {
    Shiny.setInputValue(
      el.dataset.ns + 'report_mark',
      { id: el.dataset.report, on: on },
      { priority: 'event' }
    );
    // The dialog's check boxes and the card headers show the same marks
    document.querySelectorAll('[data-report="' + CSS.escape(el.dataset.report) + '"]').forEach(function (other) {
      if (other === el) return;
      if (other.classList.contains('report-check')) other.checked = on;
      else other.setAttribute('aria-pressed', String(on));
    });
  }

  document.addEventListener('click', function (e) {
    var toggle = e.target.closest('.report-toggle');
    if (!toggle) return;
    e.preventDefault();
    e.stopPropagation();
    var on = toggle.getAttribute('aria-pressed') !== 'true';
    toggle.setAttribute('aria-pressed', String(on));
    mark(toggle, on);
  });

  document.addEventListener('change', function (e) {
    if (e.target.classList && e.target.classList.contains('report-check')) {
      mark(e.target, e.target.checked);
    }
  });

  $(document).on('shiny:connected', function () {
    Shiny.addCustomMessageHandler('kiwi-report-state', function (msg) {
      var dialog = document.getElementById(msg.dialog);
      if (!dialog) return;
      dialog.dataset.state = msg.state;
      var modal = dialog.closest('.modal-content') || document;
      modal.querySelectorAll('.report-footer').forEach(function (el) {
        el.style.display = el.dataset.show === msg.state ? '' : 'none';
      });
      // The finished report is saved where the browser puts downloads
      if (msg.state === 'done') {
        var link = document.getElementById(msg.download);
        if (link) link.click();
      }
    });
  });
})();
