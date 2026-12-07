// "Option B": the chart and Table 2 for any combination of cities, chosen with checkboxes.
// A copy of regression.js (Option A) that reads regression-cities-data.js instead:
//   DATA.combos[cityKey] = {requests, chart: {n, results: {controlKey: {model}}}, table: {column: {model}}}
//   cityKey = 5 digits in checkbox order (LA, Washington, Dallas, Baltimore, St. Louis),
//   e.g. "10010" = Los Angeles + Baltimore.
// If the group keeps only one option, delete the other one's files (see the R script's header).
(function () {
  var DATA = window.REGRESSION_CITIES_DATA;
  if (!DATA) return;

  var MODELS  = ["ols", "logit", "probit"];
  var SHORT   = { ols: "OLS", logit: "Logit", probit: "Probit" };
  var COLUMNS = ["1", "2", "3"];
  var LABELS  = {
    guest_black:           "Guest has an African American–sounding name",
    host_race_black:       "Host is African American",
    host_gender_M:         "Host is a man",
    multiple_listings_new: "Host has more than one listing",
    shared_property:       "Guest would share the home",
    ten_reviews:           "Listing has 10+ reviews",
    log_price:             "Price of the listing (log)"
  };
  var PAPER = ["host_race_black", "host_gender_M", "multiple_listings_new",
               "shared_property", "ten_reviews", "log_price"];
  var SMALL = 1000;   // fewer answered requests than this -> "very little data" warning

  function $(id) { return document.getElementById(id); }
  function pct(x)    { return Math.round(x * 100) + "%"; }
  function points(x) { return (x * 100).toFixed(1).replace("-", "−"); }
  function num(x, d) { return x.toFixed(d).replace("-", "−"); }
  function pText(p)  { return p < 0.001 ? "p < 0.001" : "p = " + p.toFixed(3); }
  function tText(m, e) { return (m === "ols" ? "t" : "z") + " = " + num(e[0] / e[1], 2) + " · " + pText(e[2]); }
  function testText(m, tst) {
    return (m === "ols" ? "F(" + tst[1] + ", " + tst[2] + ")" : "χ²(" + tst[1] + ")") +
           " = " + num(tst[0], 2) + ", " + pText(tst[3]);
  }

  // ---------- City checkboxes: one "All cities" box + one box per city ----------
  // group = the id of the checkbox group; returns the 5-digit key, or "" if none is ticked
  function setupCities(group, onChange) {
    var all   = document.querySelector("#" + group + ' input[data-city="all"]');
    var boxes = Array.prototype.slice.call(document.querySelectorAll("#" + group + " input[data-city]"))
                  .filter(function (b) { return b.dataset.city !== "all"; });
    function key() { return boxes.map(function (b) { return b.checked ? "1" : "0"; }).join(""); }
    all.addEventListener("change", function () {
      boxes.forEach(function (b) { b.checked = all.checked; });
      onChange();
    });
    boxes.forEach(function (b) {
      b.addEventListener("change", function () {
        all.checked = boxes.every(function (x) { return x.checked; });
        onChange();
      });
    });
    return function () { var k = key(); return k.indexOf("1") >= 0 ? k : ""; };
  }

  // ---------- Warning under the city boxes ----------
  function warn(el, cityKey) {
    if (!cityKey) {
      el.innerHTML = "Tick at least one city.";
      el.className = "rc-warning show";
      return;
    }
    var combo = DATA.combos[cityKey];
    var nCities = cityKey.split("1").length - 1;
    var msgs = [];
    if (combo.requests < SMALL) {
      msgs.push("<strong>Very little data:</strong> only " + combo.requests.toLocaleString("en-US") +
                " requests. The 95% ranges are wide, so these numbers say little on their own.");
    }
    if (nCities === 1) {
      msgs.push("<strong>One city only:</strong> its 95% ranges rest on just 20 name groups, so read them with caution.");
    }
    el.innerHTML = msgs.join("<br>");
    el.className = "rc-warning" + (msgs.length ? " show" : "") + (combo.requests < SMALL ? " strong" : "");
  }

  // ---------- The chart ----------
  // One y-axis for every city combination (so the dots stay comparable when the cities change):
  // from the lowest to the highest 95% bound in the data, rounded out to 5%.
  var lo = 1, hi = 0;
  Object.keys(DATA.combos).forEach(function (ck) {
    var res = DATA.combos[ck].chart.results;
    Object.keys(res).forEach(function (k) {
      MODELS.forEach(function (mod) {
        ["white", "black"].forEach(function (g) {
          lo = Math.min(lo, res[k][mod][g][1]); hi = Math.max(hi, res[k][mod][g][2]);
        });
      });
    });
  });
  var Y0 = Math.floor(lo * 20) / 20, Y1 = Math.ceil(hi * 20) / 20;

  function whisker(cls, xm, y1, y2) {
    return '<line class="' + cls + '" x1="' + xm + '" x2="' + xm + '" y1="' + y1 + '" y2="' + y2 + '"/>' +
           '<line class="' + cls + '" x1="' + (xm - 5) + '" x2="' + (xm + 5) + '" y1="' + y1 + '" y2="' + y1 + '"/>' +
           '<line class="' + cls + '" x1="' + (xm - 5) + '" x2="' + (xm + 5) + '" y1="' + y2 + '" y2="' + y2 + '"/>';
  }

  function drawDots(res) {
    var svg = $("rc-curve");
    var W = svg.clientWidth || 600;
    var H = W < 480 ? 300 : 360;
    var m = { left: 40, right: 6, top: 24, bottom: 56 };
    var w = W - m.left - m.right, h = H - m.top - m.bottom;
    svg.setAttribute("viewBox", "0 0 " + W + " " + H);
    svg.setAttribute("height", H);
    function y(p) { return +(m.top + (Y1 - p) / (Y1 - Y0) * h).toFixed(1); }

    var out = "";
    var step = 0.05;
    for (var p = Y0; p <= Y1 + 1e-9; p += step) {
      out += '<line class="grid" x1="' + m.left + '" x2="' + (m.left + w) + '" y1="' + y(p) + '" y2="' + y(p) + '"/>' +
             '<text class="tick" x="' + (m.left - 8) + '" y="' + (y(p) + 4) + '" text-anchor="end">' + Math.round(p * 100) + '%</text>';
    }
    var groupW = w / 3;
    var d = Math.min(30, groupW * 0.2);
    MODELS.forEach(function (mod, i) {
      var r = res[mod];
      var cx = m.left + groupW * (i + 0.5);
      var xw = +(cx - d).toFixed(1), xb = +(cx + d).toFixed(1);
      [["white", xw], ["black", xb]].forEach(function (g) {
        var v = r[g[0]];
        out += whisker("ci " + g[0], g[1], y(v[1]), y(v[2])) +
               '<circle class="dot ' + g[0] + '" cx="' + g[1] + '" cy="' + y(v[0]) + '" r="6"/>' +
               '<text class="val ' + g[0] + '" x="' + g[1] + '" y="' + (y(v[2]) - 7) + '" text-anchor="middle">' + pct(v[0]) + '</text>';
      });
      var gap = points(r.gap[0]);
      out += '<text class="xlab" x="' + cx + '" y="' + (y(Y0) + 18) + '" text-anchor="middle">' + SHORT[mod] + '</text>' +
             '<text class="tick" x="' + cx + '" y="' + (y(Y0) + 34) + '" text-anchor="middle">' +
             (groupW >= 80 ? 'Gap: ' + gap : 'Gap:<tspan x="' + cx + '" dy="13">' + gap + '</tspan>') + '</text>';
    });
    svg.innerHTML = out;
  }

  var controlBoxes = document.querySelectorAll("#rc-controls input");
  function controlKey() {
    return DATA.controls.map(function (name) {
      var box = document.querySelector('#rc-controls input[data-control="' + name + '"]');
      return box.checked ? "1" : "0";
    }).join("");
  }

  var chartCityKey = setupCities("rc-chart-cities", updateChart);
  function updateChart() {
    var ck = chartCityKey();
    warn($("rc-chart-warning"), ck);
    if (!ck) return;                                  // nothing ticked: keep the last drawing
    var combo = DATA.combos[ck];
    drawDots(combo.chart.results[controlKey()]);
    $("rc-chart-n").textContent = combo.chart.n.toLocaleString("en-US");
  }
  controlBoxes.forEach(function (b) { b.addEventListener("change", updateChart); });
  document.querySelectorAll("#rc-presets button").forEach(function (b) {
    b.addEventListener("click", function () {
      var preset = b.dataset.preset;
      controlBoxes.forEach(function (box) {
        box.checked = (preset === "all") || (preset === "paper" && PAPER.indexOf(box.dataset.control) >= 0);
      });
      updateChart();
    });
  });
  window.addEventListener("resize", updateChart);

  // ---------- The table ----------
  var tableModel = "ols";
  var modelButtons = document.querySelectorAll("#rc-table-models button");
  var tableCityKey = setupCities("rc-table-cities", drawTable);

  function drawTable() {
    var ck = tableCityKey();
    warn($("rc-table-warning"), ck);
    modelButtons.forEach(function (b) { b.classList.toggle("active", b.dataset.model === tableModel); });
    if (!ck) return;
    var T = DATA.combos[ck].table, m = tableModel;
    function row(label, cellFn, cls) {
      return "<tr" + (cls ? ' class="' + cls + '"' : "") + '><th scope="row">' + label + "</th>" +
             COLUMNS.map(function (c) { return "<td>" + cellFn(T[c][m]) + "</td>"; }).join("") + "</tr>";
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
    $("rc-table-body").innerHTML = html;
  }
  modelButtons.forEach(function (b) {
    b.addEventListener("click", function () { tableModel = b.dataset.model; drawTable(); });
  });

  updateChart();
  drawTable();
})();
