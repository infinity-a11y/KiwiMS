// Keeps what is typed or pasted into a number field within its limits. The
// browser applies min and max to the arrows of the field only.
// number_field() (ui_components.R) marks fields for whole numbers and those
// that may stay blank. Values the server sets are left to its own checks.
(function () {
  function labelOf(el) {
    var row = el.closest('.param-row, .settings-param, tr');
    var label = row ? row.firstElementChild
      : el.closest('.shiny-input-container').querySelector('label');
    return label ? label.innerText.trim() : '';
  }

  function correct(el, value) {
    el.value = value;
    $(el).trigger('change'); // to the server at once, not debounced
    var text = document.createElement('span');
    text.textContent = labelOf(el) + ': set to ' + value +
      (el.min !== '' && el.max !== ''
        ? ' (allowed: ' + +el.min + ' \u2013 ' + +el.max +
          ('whole' in el.dataset ? ', whole numbers' : '') + ')'
        : '');
    Shiny.notifications.show({
      id: 'number-limits', html: text.outerHTML, type: 'warning', duration: 4000
    });
  }

  function limited(el, value) {
    if (el.max !== '' && value > +el.max) return +el.max;
    if (el.min !== '' && value < +el.min) return +el.min;
    return value;
  }

  // The number fields of the app; capture, so it runs before Shiny reads them
  function on(type, handler) {
    document.addEventListener(type, function (e) {
      if (e.target.matches && e.target.matches('.shiny-input-container input[type=number]')) {
        handler(e.target);
      }
    }, true);
  }

  on('focusin', function (el) { el.dataset.before = el.value; });

  // While typing only what further digits cannot bring back into the limits:
  // the 1 of a 15 may be below the minimum
  on('input', function (el) {
    if (el.value === '') return;
    var value = +el.value;
    var limit = limited(el, value);
    if (limit !== value && Math.abs(value) > Math.abs(limit)) correct(el, limit);
  });

  // Leaving the field, or Enter
  on('change', function (el) {
    if (el.value === '') {
      if (!('optional' in el.dataset) && el.dataset.before) {
        correct(el, el.dataset.before);
      }
      return;
    }
    var value = +el.value;
    var right = limited(el, 'whole' in el.dataset ? Math.round(value) : value);
    if (right !== value) correct(el, right);
    el.dataset.before = el.value;
  });
})();
