// Cost of discrimination, as in Edelman, Luca & Svirsky (2017), Section III.F:
// cost = (1 - chance of replacement guest) * (price - 3% Airbnb fee)
(function () {
  var FEE = 0.03;
  var MAX_PRICE = 500 * (1 - FEE); // scale of the bars

  var price = document.getElementById("price");
  var fill = document.getElementById("fill");
  var presets = document.querySelectorAll(".presets button");

  function dollars(x) { return "$" + Math.round(x).toLocaleString("en-US"); }

  function update() {
    var p = Number(price.value);
    var f = Number(fill.value) / 100;
    var net = p * (1 - FEE);          // revenue if the guest is accepted
    var reject = f * net;             // expected revenue after a rejection
    var cost = net - reject;          // = (1 - f) * net

    document.getElementById("price-out").textContent = dollars(p);
    document.getElementById("fill-out").textContent = Math.round(f * 100) + "%";
    document.getElementById("cost-out").textContent = dollars(cost);
    document.getElementById("val-accept").textContent = dollars(net);
    document.getElementById("val-reject").textContent = dollars(reject);

    document.getElementById("bar-accept").style.width = (net / MAX_PRICE * 100) + "%";
    document.getElementById("bar-reject").style.width = (reject / MAX_PRICE * 100) + "%";
    document.getElementById("bar-gap").style.width = (cost / MAX_PRICE * 100) + "%";

    presets.forEach(function (b) {
      b.classList.toggle("active", Number(b.dataset.fill) === Number(fill.value));
    });
  }

  price.addEventListener("input", update);
  fill.addEventListener("input", update);
  presets.forEach(function (b) {
    b.addEventListener("click", function () { fill.value = b.dataset.fill; update(); });
  });

  update();
})();
