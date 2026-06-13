(function() {
  var timeFormatter = new Intl.DateTimeFormat('en-GB', {
    timeZone: 'Asia/Manila',
    hour: '2-digit',
    minute: '2-digit',
    second: '2-digit',
    hour12: false
  });
  var dateFormatter = new Intl.DateTimeFormat('en-PH', {
    timeZone: 'Asia/Manila',
    month: 'short',
    day: '2-digit'
  });

  function tick() {
    var d = new Date();
    var clockEl = document.getElementById('live_clock');
    var dateEl = document.getElementById('live_date');
    if (clockEl) clockEl.textContent = timeFormatter.format(d);
    if (dateEl) dateEl.textContent = dateFormatter.format(d).toUpperCase() + ' PHT';
  }
  tick();
  setInterval(tick, 1000);
})();

// Browser geolocation for evacuation routes. We handle the button click
// entirely on the client side so there's no server round-trip that could
// race against Shiny's message-handler registration.
$(document).on('click', '#locate_me', function() {
  if (!navigator.geolocation) {
    Shiny.setInputValue('user_location_error',
      'Geolocation is not supported by this browser.', {priority: 'event'});
    return;
  }
  navigator.geolocation.getCurrentPosition(
    function(pos) {
      Shiny.setInputValue('user_location', {
        lat: pos.coords.latitude,
        lng: pos.coords.longitude,
        accuracy: pos.coords.accuracy
      }, {priority: 'event'});
    },
    function(err) {
      Shiny.setInputValue('user_location_error',
        err.message || 'Unable to retrieve your location.', {priority: 'event'});
    },
    { enableHighAccuracy: true, timeout: 10000, maximumAge: 60000 }
  );
});

// Leaflet maps measure their container when first rendered; if that happens
// while a tab pane is hidden or mid fade-in, the map gets a wrong size and
// only loads a corner of tiles. Re-measure after every tab switch, once the
// 0.25s tab-pane animation has finished.
$(document).on('shown.bs.tab', 'a[data-toggle="tab"]', function() {
  setTimeout(function() {
    window.dispatchEvent(new Event('resize'));
  }, 300);
});

// Bootstrap 3 inserts a .dropdown-backdrop div whenever a li.dropdown is
// activated. That backdrop sits above the sidebar (z-index 990 vs 810) and
// swallows clicks, making the Overview sidebar link unreachable. We watch
// the body for the insertion and immediately remove the element so it can
// never block sidebar navigation.
document.addEventListener('DOMContentLoaded', function() {
  var observer = new MutationObserver(function(mutations) {
    mutations.forEach(function(m) {
      m.addedNodes.forEach(function(node) {
        if (node.nodeType === 1 && node.classList.contains('dropdown-backdrop')) {
          node.parentNode.removeChild(node);
        }
      });
    });
  });
  observer.observe(document.body, { childList: true });
});
