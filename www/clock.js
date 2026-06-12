(function() {
  function pad(n) { return String(n).padStart(2, '0'); }
  function tick() {
    var d = new Date();
    var t = pad(d.getHours()) + ':' + pad(d.getMinutes()) + ':' + pad(d.getSeconds());
    var el = document.getElementById('live_clock');
    if (el) el.textContent = t;
  }
  tick();
  setInterval(tick, 1000);
})();
