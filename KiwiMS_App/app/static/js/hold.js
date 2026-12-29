// Page block that ends by itself
// The blocking overlay stays up from a click until its outcome is on the page:
// the server is idle and nothing in view is still being drawn. Being tied to
// that state and not to a message, it also ends after an error, a refused run
// or a lost connection. The overlay's own display, which other code switches
// directly, does not end it.
//   <button data-hold="name">   raised by the click
//   <button data-hold="name" data-hold-wait>
//                               the same as {name, wait: true} below
//   <select data-hold-change="name">   raised by a choice of the user
//   message kiwi-hold {name}    raised by the server
//   message kiwi-hold {name, wait: true}
//                               the same for work Shiny does not count as busy
//                               (a later() callback): stays up until {name, off}
//   message kiwi-hold {name, off: true}
(function () {
  var STEP = 100;    // ms between two looks at the page
  var QUIET = 5;     // looks without activity that end a hold
  var START = 20;    // looks the server has to pick up the click
  var STUCK = 100;   // looks an idle server may leave something undrawn
  var WAIT = 1200;   // the longest a `wait` lasts, in looks of an idle server
  var timers = {};

  function sync() {
    var el = document.getElementById('blocking-overlay');
    if (el) el.classList.toggle('held', Object.keys(timers).length > 0);
  }

  function release(name) {
    clearInterval(timers[name]);
    delete timers[name];
    sync();
  }

  // An output being updated, or one whose spinner still turns
  var DRAWING = '.recalculating, .is-busy, .waiter-overlay, ' +
    '.load-container:not(.shiny-spinner-hidden)';

  function drawing() {
    return Array.prototype.some.call(
      document.querySelectorAll(DRAWING),
      function (el) {
        return el.getClientRects().length > 0 &&
          getComputedStyle(el).visibility !== 'hidden';
      }
    );
  }

  function hold(name, wait) {
    var looks = 0, idle = 0, quiet = 0, picked = false;
    clearInterval(timers[name]);
    timers[name] = setInterval(function () {
      var busy = document.documentElement.classList.contains('shiny-busy');
      picked = picked || busy || ++looks > START;
      idle = busy ? 0 : idle + 1;
      quiet = busy || !picked || drawing() ? 0 : quiet + 1;
      if (wait ? idle >= WAIT : quiet >= QUIET || idle >= STUCK) release(name);
    }, STEP);
    sync();
  }

  document.addEventListener('click', function (e) {
    var button = e.target.closest('[data-hold]');
    if (!button || button.disabled) return;
    // Enter and Space do not press it again
    button.blur();
    hold(button.dataset.hold, 'holdWait' in button.dataset);
  });

  // An update by the server comes as a jQuery event, which this does not hear
  document.addEventListener('change', function (e) {
    var field = e.target.closest('[data-hold-change]');
    if (field) hold(field.dataset.holdChange);
  });

  $(document).on('shiny:disconnected', function () {
    Object.keys(timers).forEach(release);
  });

  $(document).on('kiwi:release', function (e, name) { release(name); });

  $(document).on('shiny:connected', function () {
    Shiny.addCustomMessageHandler('kiwi-hold', function (msg) {
      if (msg.off) release(msg.name);
      else hold(msg.name, msg.wait);
    });
  });
})();
