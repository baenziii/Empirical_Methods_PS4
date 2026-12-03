// "Name vs. name" section.
// names-data.js (written by website_names.R) must be loaded first: it puts the
// counts for the 20 guest names into window.NAMES_DATA, e.g.
// {name: "Allison", race: "white", gender: "female", requests: 300, yes: 150}.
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

  // ---------- 2. Draw one side of the bar ----------
  // The bar is always full. Each side gets a part proportional to its name's chance of
  // a yes (flex-grow): 49% vs. 42% splits the bar 54 : 46. The label shows the real chance.
  function drawSide(side, sel) {
    var d = info[sel.value];
    var p = d.yes / d.requests;        // share of requests the hosts said yes to
    var el = $("duel-" + side);
    el.dataset.race = d.race;          // the colour: white- or African American-sounding
    sel.dataset.race = d.race;         // the name in the title gets the same colour
    el.style.flexGrow = Math.round(p * 1000);   // its part of the bar (times 1000: browsers
                                                // leave a gap if the parts add up to less than 1)
    $("duel-val-" + side).textContent = Math.round(p * 100) + "%";
    el.title = d.name + ": " + d.yes + " of " + d.requests + " requests accepted";
  }

  function update() {
    drawSide("a", selA);
    drawSide("b", selB);
  }

  // ---------- 3. Start ----------
  fillMenu(selA);
  fillMenu(selB);
  selA.value = "Allison";              // the two names from the top of the page
  selB.value = "Lakisha";
  selA.addEventListener("change", update);
  selB.addEventListener("change", update);
  update();
})();
