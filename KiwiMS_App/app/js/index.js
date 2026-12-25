$(document).on('shown.bs.tab', 'a[data-bs-toggle=\"tab\"], a[data-toggle=\"tab\"]', function (e) {
  var target = $(e.target).attr('data-bs-target') || $(e.target).attr('href') || $(e.target).attr('data-target');
  if (!target) return;
  target = target.replace('#', '');

  function tryFix() {
    $('#' + target).find('[id$=\"_proteins_table\"], .rHandsontableOutput, .html-widget-output').each(function () {
      var el = this;
      var id = el.id;

      var widget = HTMLWidgets.getInstance(el);
      if (widget && widget.hot) {
        widget.hot.updateSettings({});
        widget.hot.render();
        console.log('Smooth render via RAF for ' + id);
      } else {
        // fallback
        $(window).trigger('resize');
      }
    });
  }

  // First attempt soon, then one more synced to paint if needed
  setTimeout(tryFix, 50);                   // very early attempt
  requestAnimationFrame(function () {
    requestAnimationFrame(tryFix);          // double-RAF → after next layout/paint
  });
});

$(document).on('shown.bs.modal', () => {
  const preElement = document.getElementById('app-deconvolution_main-logtext');
  if (!preElement) {
    return;
  }

  let shouldAutoScroll = true;

  // Update scroll state when user scrolls
  preElement.addEventListener('scroll', () => {
    const atBottom = (preElement.scrollHeight - preElement.scrollTop
      - preElement.clientHeight) <= 10;
    shouldAutoScroll = atBottom;
  });

  // When Shiny updates the output, decide whether to scroll
  $(document).on('shiny:value', (event) => {
    if (event.name === 'app-deconvolution_main-logtext') {
      setTimeout(() => {
        if (shouldAutoScroll) {
          preElement.scrollTo({ top: preElement.scrollHeight, behavior: 'smooth' });
        }
      }, 50);
    }
  });
});

export function smartScroll(elementID) {
  const preElement = document.getElementById(elementID);
  if (!preElement) {
    return;
  }

  let shouldAutoScroll = true;

  preElement.scrollTo({ top: preElement.scrollHeight, behavior: 'smooth' });

  // Update scroll state when user scrolls
  preElement.addEventListener('scroll', () => {
    const atBottom = (preElement.scrollHeight - preElement.scrollTop
      - preElement.clientHeight) <= 10;
    shouldAutoScroll = atBottom;
  });

  // When Shiny updates the output, decide whether to scroll
  $(document).on('shiny:value', (event) => {
    if (event.name === elementID) {
      setTimeout(() => {
        if (shouldAutoScroll) {
          preElement.scrollTo({ top: preElement.scrollHeight, behavior: 'smooth' });
        }
      }, 50);
    }
  });
}
