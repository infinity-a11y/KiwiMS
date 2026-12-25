// Style work of Shiny that grows with the page (loaded for the whole page)
// With results open the page holds some 20,000 elements, and restyling it takes
// 50 - 150 ms. Shiny caused that many times over:
//   - for every plot it reports the colours and font around it to the server, by
//     inserting a link and reading its colour, on each resize, tab and panel
//     switch. Nothing here reads them (getCurrentOutputInfo()).
//   - a rule of its stylesheet, "X:has(> *).recalculating > *", makes any
//     element inserted into an output restyle the page, and plotly inserts one
//     per text it measures. The :has() says nothing "> *" does not, so the rule
//     means the same without it.
(function () {
  $(document).on('shiny:bound', function (e) {
    if (e.target.classList.contains('html-widget-output')) {
      e.target.classList.remove('shiny-report-theme');
    }
  });

  var REDUNDANT = /:has\(>\s*\*\)(?=\.recalculating\s*>\s*\*)/g;

  function simplify(rules) {
    Array.prototype.forEach.call(rules, function (rule) {
      if (rule.selectorText && rule.selectorText.search(REDUNDANT) >= 0) {
        rule.selectorText = rule.selectorText.replace(REDUNDANT, '');
      }
      if (rule.cssRules && rule.cssRules.length) simplify(rule.cssRules);
    });
  }

  $(function () {
    Array.prototype.forEach.call(document.styleSheets, function (sheet) {
      try { simplify(sheet.cssRules); } catch (err) { /* another origin's */ }
    });
  });
})();
