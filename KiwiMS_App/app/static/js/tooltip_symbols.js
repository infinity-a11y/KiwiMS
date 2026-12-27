// Sets the kinetic parameters in the plain text of any tooltip with their
// subscripts, as kinetic_symbols_html() (conversion_functions.R) does for text
// on the page. The event comes before the tooltip is placed, so its position
// fits the result.
document.addEventListener('inserted.bs.tooltip', function () {
  document.querySelectorAll('.tooltip-inner').forEach(function (tip) {
    var walker = document.createTreeWalker(tip, NodeFilter.SHOW_TEXT);
    var texts = [];
    while (walker.nextNode()) texts.push(walker.currentNode);
    texts.forEach(function (text) {
      // Every second part is a name; "KI-123" is a compound
      var parts = text.data.split(/(?<![\w-])(kinact|KI|k_obs)(?![\w-])/);
      if (parts.length === 1) return;
      text.replaceWith.apply(text, parts.map(function (part, i) {
        if (i % 2 === 0) return part;
        var symbol = document.createElement('span');
        var sub = document.createElement('sub');
        sub.textContent = part.slice(1).replace('_', '');
        symbol.append(part[0], sub);
        return symbol;
      }));
    });
  });
});
