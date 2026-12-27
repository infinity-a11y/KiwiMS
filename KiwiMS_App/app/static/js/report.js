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

  // The box of a group: ticked with all of its elements, a dash with some
  function updateGroups() {
    document.querySelectorAll('.report-check-all').forEach(function (all) {
      var boxes = usable(all);
      var on = boxes.filter(function (b) { return b.checked; }).length;
      all.checked = on > 0 && on === boxes.length;
      all.indeterminate = on > 0 && on < boxes.length;
    });
  }

  function usable(all) {
    return Array.from(
      all.closest('fieldset').querySelectorAll('.report-check:not(:disabled)')
    );
  }

  $(document).on('show.bs.modal', updateGroups);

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
    var box = e.target;
    if (!box.classList) return;
    if (box.classList.contains('report-check')) {
      mark(box, box.checked);
      updateGroups();
    } else if (box.classList.contains('report-check-all')) {
      usable(box).forEach(function (other) {
        if (other.checked === box.checked) return;
        other.checked = box.checked;
        mark(other, box.checked);
      });
    }
  });

  $(document).on('shiny:connected', function () {
    Shiny.addCustomMessageHandler('kiwi-report-state', function (msg) {
      // Written, failed or cancelled: the block of the last step ends
      if (msg.state !== 'running') $(document).trigger('kiwi:release', 'report');
      var dialog = document.getElementById(msg.dialog);
      if (!dialog) return;
      dialog.dataset.state = msg.state;
      // The finished report is saved where the browser puts downloads
      if (msg.state === 'done') {
        var link = document.getElementById(msg.download);
        if (link) link.click();
      }
    });
  });
})();
