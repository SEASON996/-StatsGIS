/* ==========================================================================
   scripts.js - Custom JavaScript for StatsGIS
   ========================================================================== */

// This file is intentionally minimal.
// All interactive functionality is handled by Shiny/Leaflet R bindings.
// Use this file for any future custom JS enhancements.

$(document).ready(function() {
  // Adjust eagle eye map height on window resize
  function adjustEagleEye() {
    var mapHeight = $('#main_map').height();
    if (mapHeight > 300) {
      $('#eagle_eye_panel').css({
        'width': '180px',
        'height': '140px'
      });
    }
  }

  // Initial adjustment
  setTimeout(adjustEagleEye, 1000);

  // Re-adjust on resize
  $(window).resize(function() {
    adjustEagleEye();
  });
});
