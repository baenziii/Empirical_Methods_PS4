// "Does the gap show up in every city?" chart.
// regression-data.js (written by website_regressions.R) must be loaded first:
//   DATA.per_city = [{name, n, white, black, gap: [estimate, low, high], p}, ...]
//   first row = all 5 cities, then each city, biggest first.
// One row per city: a dot for the gap (African American minus white names, in
// percentage points) and a line for its 95% range. Left of zero = fewer yeses
// for African American-sounding names.
(function () {
  var DATA = window.REGRESSION_DATA;
  if (!DATA || !DATA.per_city) return;
  var svg = document.getElementById("city-chart");
  if (!svg) return;
  var rows = DATA.per_city;

  function points(x) { return (x * 100).toFixed(1).replace("-", "−"); }   // -0.066 -> "−6.6"
  function pct(x)    { return Math.round(x * 100) + "%"; }

  function draw() {
    var W = svg.clientWidth || 640;
    var narrow = W < 520;
    var m = { left: narrow ? 118 : 190, right: narrow ? 46 : 64, top: 12, bottom: narrow ? 52 : 40 };
    var rowH = narrow ? 44 : 40;
    var H = m.top + rows.length * rowH + 10 + m.bottom;   // +10: gap under the "all" row
    var w = W - m.left - m.right;
    svg.setAttribute("viewBox", "0 0 " + W + " " + H);
    svg.setAttribute("height", H);

    // x-axis from -30 to +10 points: wide enough for every city's 95% range
    var X0 = -0.30, X1 = 0.10;
    function x(v) { return +(m.left + (v - X0) / (X1 - X0) * w).toFixed(1); }
    var yBottom = m.top + rows.length * rowH + 10;

    var out = "";
    [-0.30, -0.20, -0.10, 0, 0.10].forEach(function (t) {
      out += '<line class="' + (t === 0 ? "zero" : "grid") + '" x1="' + x(t) + '" x2="' + x(t) +
             '" y1="' + m.top + '" y2="' + yBottom + '"/>' +
             '<text class="tick" x="' + x(t) + '" y="' + (yBottom + 16) + '" text-anchor="middle">' +
             (t > 0 ? "+" : "") + Math.round(t * 100).toString().replace("-", "−") + '</text>';
    });
    // under the axis: which side means what (on phones on two lines)
    out += narrow
      ? '<text class="tick axis-note" x="0" y="' + (yBottom + 32) + '">← African American names' +
        '<tspan x="0" dy="13">accepted less often</tspan></text>'
      : '<text class="tick axis-note" x="' + x(X0) + '" y="' + (yBottom + 32) + '">← African American names accepted less often</text>';

    rows.forEach(function (r, i) {
      var cy = m.top + i * rowH + rowH / 2 + (i > 0 ? 10 : 0);   // the cities sit a little below "all"
      var cls = i === 0 ? "row-all" : "row-city";
      var tip = r.name + ": " + r.n.toLocaleString("en-US") + " requests. Accepted: " + pct(r.white) +
                " (white-sounding names) vs. " + pct(r.black) + " (African American–sounding names). Gap " +
                points(r.gap[0]) + " points, 95% range " + points(r.gap[1]) + " to " + points(r.gap[2]) + ".";
      out += '<g class="' + cls + '"><title>' + tip + '</title>' +
             '<rect class="hit" x="0" y="' + (cy - rowH / 2) + '" width="' + W + '" height="' + rowH + '"/>' +
             '<text class="name" x="0" y="' + (cy - 2) + '">' + r.name + '</text>' +
             '<text class="n" x="0" y="' + (cy + 13) + '">' + r.n.toLocaleString("en-US") + ' requests</text>' +
             '<line class="ci" x1="' + x(r.gap[1]) + '" x2="' + x(r.gap[2]) + '" y1="' + cy + '" y2="' + cy + '"/>' +
             '<line class="ci" x1="' + x(r.gap[1]) + '" x2="' + x(r.gap[1]) + '" y1="' + (cy - 5) + '" y2="' + (cy + 5) + '"/>' +
             '<line class="ci" x1="' + x(r.gap[2]) + '" x2="' + x(r.gap[2]) + '" y1="' + (cy - 5) + '" y2="' + (cy + 5) + '"/>' +
             '<circle class="dot" cx="' + x(r.gap[0]) + '" cy="' + cy + '" r="' + (i === 0 ? 7 : 6) + '"/>' +
             '<text class="val" x="' + (W - 2) + '" y="' + (cy + 5) + '" text-anchor="end">' + points(r.gap[0]) + '</text>' +
             '</g>';
      if (i === 0) {
        out += '<line class="sep" x1="0" x2="' + W + '" y1="' + (cy + rowH / 2 + 5) + '" y2="' + (cy + rowH / 2 + 5) + '"/>';
      }
    });
    svg.innerHTML = out;
  }

  window.addEventListener("resize", draw);
  draw();
})();
