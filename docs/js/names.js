// "Name vs. name" section ("Name game" in the menu).
// names-data.js (written by website_names.R) must be loaded first: it puts the
// counts for the 20 guest names into window.NAMES_DATA, e.g.
// {name: "Allison", race: "white", gender: "female", requests: 300, yes: 150}.
//
// The two drop-down menus pick two names. Each name gets one bar, from 0 to 100%,
// filled up to the name's acceptance rate.
(function () {
  var DATA = window.NAMES_DATA;
  if (!DATA) return;                   // stop quietly if the data file did not load

  var info = {};                       // name -> its counts
  DATA.forEach(function (d) { info[d.name] = d; });

  // The groups in the drop-down menus
  var GROUPS = [["white", "female", "White-sounding · women"],
                ["white", "male",   "White-sounding · men"],
                ["black", "female", "African American–sounding · women"],
                ["black", "male",   "African American–sounding · men"]];

  function $(id) { return document.getElementById(id); }
  var selA = $("name-a"), selB = $("name-b");

  // ---------- 1. Fill a drop-down menu with the 20 names ----------
  function fillMenu(sel) {
    GROUPS.forEach(function (g) {
      var group = document.createElement("optgroup");
      group.label = g[2];
      DATA.forEach(function (d) {
        if (d.race === g[0] && d.gender === g[1]) group.appendChild(new Option(d.name, d.name));
      });
      sel.appendChild(group);
    });
  }

  function rate(d) { return d.yes / d.requests; }          // share of requests the hosts said yes to
  function pct(d)  { return Math.round(rate(d) * 100); }   // the same in whole percent, as shown

  // ---------- 2. The sentence under the bars ----------
  // The gap is computed from the rounded percentages, so it always matches the
  // numbers on the page (50% and 43%: 7 points).
  function gapSentence(a, b) {
    if (a.name === b.name) return "Pick two different names.";
    var gap = pct(a) - pct(b);
    if (gap === 0) return a.name + " and " + b.name + " were accepted about equally often.";
    var more = gap > 0 ? a : b, less = gap > 0 ? b : a;
    return more.name + " was accepted " + Math.abs(gap) + " percentage points more often than " + less.name + ".";
  }

  // ---------- 3. One bar per name, each from 0 to 100% ----------
  function drawBar(side, d) {
    var row = $("ng-bar-" + side);
    row.dataset.race = d.race;         // the colour: white- or African American-sounding
    row.querySelector(".ng-name").textContent = d.name;
    row.querySelector(".ng-fill").style.width = (rate(d) * 100) + "%";
    row.querySelector(".ng-val").textContent = pct(d) + "%";
    row.title = d.name + ": " + d.yes + " of " + d.requests + " requests accepted";
  }

  function update() {
    var a = info[selA.value], b = info[selB.value];
    selA.dataset.race = a.race;        // the name in the title gets the same colour
    selB.dataset.race = b.race;
    drawBar("a", a);
    drawBar("b", b);
    $("ng-note").textContent = gapSentence(a, b);
  }

  // ---------- 4. Start ----------
  fillMenu(selA);
  fillMenu(selB);
  selA.value = "Allison";              // the two names from the top of the page
  selB.value = "Lakisha";
  selA.addEventListener("change", update);
  selB.addEventListener("change", update);
  update();
})();
