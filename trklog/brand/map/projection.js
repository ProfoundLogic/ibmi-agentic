/*
 * Arco brand kit - projection for map/italy.svg
 * Spherical Mercator cropped to lng 6.0..19.0, lat 35.2..47.4, viewBox 0 0 1000 1255.2.
 * Constants mirror map/projection.json (written by tools/build-map.py) - keep them in step.
 *
 *   ArcoMap.project(lat, lng)   -> { x, y } in viewBox units
 *   ArcoMap.unproject(x, y)     -> { lat, lng }
 *
 * Works as a classic <script> (sets window.ArcoMap) or a CommonJS module.
 */
(function (root) {
  'use strict';
  var LNG_MIN = 6.0, LNG_MAX = 19.0, LAT_MIN = 35.2, LAT_MAX = 47.4, WIDTH = 1000;
  var D2R = Math.PI / 180;
  function mercY(lat) { return Math.log(Math.tan(Math.PI / 4 + lat * D2R / 2)); }
  var SCALE = WIDTH / ((LNG_MAX - LNG_MIN) * D2R);
  var Y_TOP = mercY(LAT_MAX);
  var HEIGHT = (Y_TOP - mercY(LAT_MIN)) * SCALE;
  var api = {
    viewBox: [0, 0, WIDTH, Math.round(HEIGHT * 10) / 10],
    bounds: { lngMin: LNG_MIN, lngMax: LNG_MAX, latMin: LAT_MIN, latMax: LAT_MAX },
    project: function (lat, lng) {
      return { x: (lng - LNG_MIN) * D2R * SCALE, y: (Y_TOP - mercY(lat)) * SCALE };
    },
    unproject: function (x, y) {
      var my = Y_TOP - y / SCALE;
      return { lat: (2 * Math.atan(Math.exp(my)) - Math.PI / 2) / D2R, lng: LNG_MIN + x / SCALE / D2R };
    },
    /* Quadratic arc between two points, bowed to the left of travel; returns an SVG path "d". */
    arc: function (a, b, bend) {
      var k = bend == null ? 0.18 : bend;
      var mx = (a.x + b.x) / 2, my = (a.y + b.y) / 2, dx = b.x - a.x, dy = b.y - a.y;
      var cx = mx - dy * k, cy = my + dx * k;
      return 'M' + a.x.toFixed(1) + ',' + a.y.toFixed(1) + 'Q' + cx.toFixed(1) + ',' + cy.toFixed(1) + ' ' + b.x.toFixed(1) + ',' + b.y.toFixed(1);
    }
  };
  if (typeof module === 'object' && module.exports) module.exports = api; else root.ArcoMap = api;
})(typeof window !== 'undefined' ? window : this);
