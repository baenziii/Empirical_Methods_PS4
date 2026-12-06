// "Name vs. name" section ("Name game" in the menu).
// names-data.js (written by website_names.R) must be loaded first: it puts the
// counts for the 20 guest names into window.NAMES_DATA, e.g.
// {name: "Allison", race: "white", gender: "female", requests: 300, yes: 150}.
//
// The two drop-down menus pick two names. Two ideas show them; the team keeps one:
//   Idea 1: one bar per name, from 0 to 100%, filled up to the name's acceptance rate.
//   Idea 2: a tug of war: a bar grows from the middle toward the name that was
//           accepted more often, and its length is the gap.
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

  // ---------- 2. The sentence under each idea ----------
  // The gap is computed from the rounded percentages, so it always matches the
  // numbers on the page (50% and 43%: 7 points).
  function gapSentence(a, b) {
    if (a.name === b.name) return "Pick two different names.";
    var gap = pct(a) - pct(b);
    if (gap === 0) return a.name + " and " + b.name + " were accepted about equally often.";
    var more = gap > 0 ? a : b, less = gap > 0 ? b : a;
    return more.name + " was accepted " + Math.abs(gap) + " percentage points more often than " + less.name + ".";
  }

  // ---------- 3. Idea 1: one bar per name, each from 0 to 100% ----------
  function drawBar(side, d) {
    var row = $("ng-bar-" + side);
    row.dataset.race = d.race;         // the colour: white- or African American-sounding
    row.querySelector(".ng-name").textContent = d.name;
    row.querySelector(".ng-fill").style.width = (rate(d) * 100) + "%";
    row.querySelector(".ng-val").textContent = pct(d) + "%";
    row.title = d.name + ": " + d.yes + " of " + d.requests + " requests accepted";
  }

  // ---------- 4. Idea 2: tug of war ----------
  // The middle of the bar means no gap; each end means a gap of HALF points.
  // The largest gap between two of the 20 names is 21 points, so 25 is enough.
  var HALF = 25;
  function drawTug(a, b) {
    var gap = (rate(a) - rate(b)) * 100;                 // > 0: the left name was accepted more often
    var w = Math.min(Math.abs(gap), HALF) / HALF * 50;   // length of the bar, in % of the whole width
    var fill = $("ng-tug-fill");
    fill.dataset.race = (gap >= 0 ? a : b).race;         // coloured like the name that is ahead
    fill.style.width = w + "%";
    fill.style.left = (gap >= 0 ? 50 - w : 50) + "%";    // from the middle to the left, or to the right
    $("ng-tug-a").textContent = a.name + " " + pct(a) + "%";
    $("ng-tug-b").textContent = pct(b) + "% " + b.name;
    $("ng-tug-a").dataset.race = a.race;
    $("ng-tug-b").dataset.race = b.race;
  }

  function update() {
    var a = info[selA.value], b = info[selB.value];
    selA.dataset.race = a.race;        // the name in the title gets the same colour
    selB.dataset.race = b.race;
    drawBar("a", a);
    drawBar("b", b);
    drawTug(a, b);
    $("ng-note-1").textContent = gapSentence(a, b);
    $("ng-note-2").textContent = gapSentence(a, b);
  }

  // ---------- 5. Start ----------
  fillMenu(selA);
  fillMenu(selB);
  selA.value = "Allison";              // the two names from the top of the page
  selB.value = "Lakisha";
  selA.addEventListener("change", update);
  selB.addEventListener("change", update);
  update();
})();
