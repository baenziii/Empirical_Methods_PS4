// "Chance of getting accepted by an Airbnb host" section.
// regression-data.js (written by website_regressions.R) must be loaded first:
// it puts all results into window.REGRESSION_DATA:
//   DATA.chart[city].results[key][model] = the chart's numbers for one combination of controls
//   DATA.chart[city].n = number of requests in the chart's sample
//   DATA.table[city][column][model] = the paper's Table 2, columns "1", "2", "3"
//   city = "all" (5 cities), "la" (Los Angeles) or "other" (the other 4 cities)
// This file only LOOKS UP results and redraws the chart and the table.
(function () {
  var DATA = window.REGRESSION_DATA;
  if (!DATA) return;                 // stop quietly if the data file did not load

  // ---------- 1. Fixed information ----------
  var MODELS  = ["ols", "logit", "probit"];
  var SHORT   = { ols: "OLS", logit: "Logit", probit: "Probit" };
  var COLUMNS = ["1", "2", "3"];     // the columns of the paper's Table 2
  var LABELS  = {                    // R variable name -> label in the table
    guest_black:           "Guest has an African American–sounding name",
    host_race_black:       "Host is African American",
    host_gender_M:         "Host is a man",
    multiple_listings_new: "Host has more than one listing",
    shared_property:       "Guest would share the home",
    ten_reviews:           "Listing has 10+ reviews",
    log_price:             "Price of the listing (log)"
  };
  // Table 2, column (3) of the paper
  var PAPER = ["host_race_black", "host_gender_M", "multiple_listings_new",
               "shared_property", "ten_reviews", "log_price"];

  // ---------- 2. Finding elements by their id ----------
  function $(id) { return document.getElementById(id); }

  // ---------- 3. Ticked boxes -> key, e.g. "1000001" ----------
  // Same order as the `controls` vector in R (DATA.controls), whatever the order on the page.
  function chartKey() {
    return DATA.controls.map(function (name) {
      var box = document.querySelector('#reg-controls input[data-control="' + name + '"]');
      return box.checked ? "1" : "0";
    }).join("");
  }

  // ---------- 4. Number formatting ----------
  function pct(x)    { return Math.round(x * 100) + "%"; }                 // 0.4945 -> "49%"
  function points(x) { return (x * 100).toFixed(1).replace("-", "−"); }    // -0.0843 -> "−8.4"
  function num(x, d) { return x.toFixed(d).replace("-", "−"); }            // -4.768 -> "−4.77"
  function pText(p)  { return p < 0.001 ? "p < 0.001" : "p = " + p.toFixed(3); }

  // ---------- 5. Test results ----------
  // t-test of one effect: t = estimate / standard error (called z for logit and probit)
  function tText(m, e) { return (m === "ols" ? "t" : "z") + " = " + num(e[0] / e[1], 2) + " · " + pText(e[2]); }
  // F-test (OLS) or chi-squared Wald test (logit, probit) of several coefficients at once;
  // tst = [statistic, df1, df2, p-value], or an empty object if nothing was tested
  function testText(m, tst) {
    return (m === "ols" ? "F(" + tst[1] + ", " + tst[2] + ")" : "χ²(" + tst[1] + ")") +
           " = " + num(tst[0], 2) + ", " + pText(tst[3]);
  }

  // ---------- 6. The chart: the three models side by side ----------
  // Six dots, drawn as SVG (the browser's TikZ): for each model the chance of a yes
  // for white-sounding and for African American–sounding names, with its 95% range.
  // res = {ols: ..., logit: ..., probit: ...}; res.ols.white = [estimate, low, high],
  // res.ols.gap = [estimate, standard error].
  function whisker(cls, xm, y1, y2) {        // a vertical line with short caps
    return '<line class="' + cls + '" x1="' + xm + '" x2="' + xm + '" y1="' + y1 + '" y2="' + y2 + '"/>' +
           '<line class="' + cls + '" x1="' + (xm - 5) + '" x2="' + (xm + 5) + '" y1="' + y1 + '" y2="' + y1 + '"/>' +
           '<line class="' + cls + '" x1="' + (xm - 5) + '" x2="' + (xm + 5) + '" y1="' + y2 + '" y2="' + y2 + '"/>';
  }

  function drawDots(res) {
    var svg = $("reg-curve");
    var W = svg.clientWidth || 600;            // draw at the width the page gives us
    var H = W < 480 ? 280 : 320;
    var m = { left: 40, right: 6, top: 24, bottom: 56 };
    var w = W - m.left - m.right, h = H - m.top - m.bottom;
    svg.setAttribute("viewBox", "0 0 " + W + " " + H);
    svg.setAttribute("height", H);

    // y-axis from 30% to 55%: a dot shows its value by its position (not by its length,
    // like a column), so the axis does not have to start at 0. Every estimate and every
    // 95% range, in all three city groups, lies between 34% and 54%. The axis stays the
    // same when the city changes, so the dots can be compared.
    var Y0 = 0.30, Y1 = 0.55;
    function y(p) { return +(m.top + (Y1 - p) / (Y1 - Y0) * h).toFixed(1); }

    var out = "";
    [0.30, 0.35, 0.40, 0.45, 0.50, 0.55].forEach(function (p) {     // horizontal grid + % labels
      out += '<line class="grid" x1="' + m.left + '" x2="' + (m.left + w) + '" y1="' + y(p) + '" y2="' + y(p) + '"/>' +
             '<text class="tick" x="' + (m.left - 8) + '" y="' + (y(p) + 4) + '" text-anchor="end">' + Math.round(p * 100) + '%</text>';
    });

    var groupW = w / 3;                         // one third of the width per model
    var d = Math.min(30, groupW * 0.2);         // distance of each dot from the centre of its model

    MODELS.forEach(function (mod, i) {
      var r = res[mod];
      var cx = m.left + groupW * (i + 0.5);     // centre of this model's pair of dots
      var xw = +(cx - d).toFixed(1), xb = +(cx + d).toFixed(1);

      [["white", xw], ["black", xb]].forEach(function (g) {
        var v = r[g[0]];                        // [estimate, low, high]
        out += whisker("ci " + g[0], g[1], y(v[1]), y(v[2])) +
               '<circle class="dot ' + g[0] + '" cx="' + g[1] + '" cy="' + y(v[0]) + '" r="6"/>' +
               '<text class="val ' + g[0] + '" x="' + g[1] + '" y="' + (y(v[2]) - 7) + '" text-anchor="middle">' + pct(v[0]) + '</text>';
      });

      // under each pair: the model's name and its gap (African American minus white, in points)
      // (on narrow screens on two lines, so the three labels do not run into each other)
      var gap = points(r.gap[0]);
      out += '<text class="xlab" x="' + cx + '" y="' + (y(Y0) + 18) + '" text-anchor="middle">' + SHORT[mod] + '</text>' +
             '<text class="tick" x="' + cx + '" y="' + (y(Y0) + 34) + '" text-anchor="middle">' +
             (groupW >= 80 ? 'Gap: ' + gap : 'Gap:<tspan x="' + cx + '" dy="13">' + gap + '</tspan>') + '</text>';
    });
    svg.innerHTML = out;
  }

  // ---------- 7. The table: the paper's Table 2, columns (1) to (3) ----------
  // DATA.table["2"].ols = { effects: {name: [estimate, standard error, p-value]},
  //                         tests: {controls: [...], all: [...]}, n: 6235, adj_r2: 0.009 }
  var tableModel = "ols";                    // chosen with the buttons under the table
  var tableCity  = "all";                    // chosen with the city buttons under the table
  var chartCity  = "all";                    // chosen with the city buttons under the chart

  function drawTable() {
    var m = tableModel;
    // one table row: a label, then one cell per column made by cellFn
    function row(label, cellFn, cls) {
      return "<tr" + (cls ? ' class="' + cls + '"' : "") + '><th scope="row">' + label + "</th>" +
             COLUMNS.map(function (c) { return "<td>" + cellFn(DATA.table[tableCity][c][m]) + "</td>"; }).join("") + "</tr>";
    }

    // Rows in four groups; the guest's row is the main result. Each number: the effect in
    // percentage points with stars for significance; its t-test shows on hover (title).
    function stars(p) { return p < 0.01 ? "***" : p < 0.05 ? "**" : p < 0.1 ? "*" : ""; }
    function attr(s)  { return s.replace(/</g, "&lt;"); }
    function group(label) { return '<tr class="reg-group"><th scope="rowgroup" colspan="4">' + label + "</th></tr>"; }
    function none() { return '<span class="reg-none">—</span>'; }
    function effectCell(r, name) {
      var e = r.effects[name];                 // undefined if this column does not have this control
      if (!e) return none();
      return '<span class="reg-est" title="' + attr(tText(m, e)) + '">' + points(e[0]) +
             '<span class="reg-star">' + stars(e[2]) + "</span></span>" +
             '<span class="reg-se">(' + (e[1] * 100).toFixed(1) + ")</span>";
    }
    function testCell(tst) {
      if (!Array.isArray(tst)) return none();
      return '<span class="reg-est" title="' + attr(testText(m, tst)) + '">' + num(tst[0], 1) +
             '<span class="reg-star">' + stars(tst[3]) + "</span></span>";
    }
    var test = m === "ols" ? "F-test" : "χ²-test";
    var html = group("The guest") +
               row(LABELS.guest_black, function (r) { return effectCell(r, "guest_black"); }, "reg-main") +
               group("The host and the listing") +
               PAPER.map(function (name) {
                 return row(LABELS[name], function (r) { return effectCell(r, name); });
               }).join("") +
               group("Tests") +
               row("Do the host and listing rows matter, taken together? (" + test + ")", function (r) { return testCell(r.tests.controls); }) +
               row("Does anything in the column matter? (" + test + ")",              function (r) { return testCell(r.tests.all); }) +
               group("Sample") +
               row("Requests", function (r) { return r.n.toLocaleString("en-US"); });
    if (m === "ols") html += row("Adjusted R² (share of the answers explained)", function (r) { return r.adj_r2.toFixed(3); });
    $("reg-table-body").innerHTML = html;

    modelButtons.forEach(function (b) {
      b.classList.toggle("active", b.dataset.model === m);
    });
    tableCityButtons.forEach(function (b) {
      b.classList.toggle("active", b.dataset.city === tableCity);
    });
  }

  // ---------- 8. Listen for clicks ----------
  // The chart: checkboxes and the None / The paper's choice / All buttons
  var boxes = document.querySelectorAll("#reg-controls input");
  function updateChart() {
    drawDots(DATA.chart[chartCity].results[chartKey()]);
    $("reg-chart-n").textContent = DATA.chart[chartCity].n.toLocaleString("en-US");
    chartCityButtons.forEach(function (b) {
      b.classList.toggle("active", b.dataset.city === chartCity);
    });
  }

  boxes.forEach(function (box) { box.addEventListener("change", updateChart); });
  var chartCityButtons = document.querySelectorAll("#reg-chart-cities button");
  chartCityButtons.forEach(function (b) {
    b.addEventListener("click", function () { chartCity = b.dataset.city; updateChart(); });
  });
  document.querySelectorAll("#reg-presets button").forEach(function (b) {
    b.addEventListener("click", function () {
      var preset = b.dataset.preset;           // "none", "paper" or "all"
      boxes.forEach(function (box) {
        box.checked = (preset === "all") ||
                      (preset === "paper" && PAPER.indexOf(box.dataset.control) >= 0);
      });
      updateChart();
    });
  });
  window.addEventListener("resize", updateChart);   // only the chart depends on the width

  // The table: the OLS / Logit / Probit buttons
  var modelButtons = document.querySelectorAll("#reg-table-models button");
  modelButtons.forEach(function (b) {
    b.addEventListener("click", function () { tableModel = b.dataset.model; drawTable(); });
  });
  var tableCityButtons = document.querySelectorAll("#reg-table-cities button");
  tableCityButtons.forEach(function (b) {
    b.addEventListener("click", function () { tableCity = b.dataset.city; drawTable(); });
  });

  updateChart();                                    // first drawing when the page loads
  drawTable();
})();
