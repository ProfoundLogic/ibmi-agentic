# Italy map

| File | What it is |
|---|---|
| `italy.svg` | Italy's 20 regions plus neighbouring coastlines, spherical Mercator, `viewBox="0 0 1000 1255.2"`, about 103 KB |
| `projection.json` | The projection constants, for any language |
| `projection.js` | `ArcoMap.project(lat, lng) → {x, y}`, `ArcoMap.unproject(x, y)`, `ArcoMap.arc(a, b, bend)` (quadratic arc path for a line). Plain script or CommonJS |
| `arco-sites.json` | Arco's 119 published sites: 1 sede (Monza), 22 hubs, 96 branches. Each has name, type, tier, province, address, lat and lng |
| `verify.html`, `verify.png` | Projection check: the four reference cities and every Arco site plotted on the map |

## Structure of `italy.svg`

* `<rect class="arco-map-sea">`: the sea.
* `<g id="neighbours">`: `path.arco-map-land[data-iso]` for France (with Corsica), Switzerland,
  Austria, Slovenia, Croatia, Tunisia, Malta and others, clipped to the frame.
* `<g id="regions">`: one `path.arco-map-region` per region, with `id="reg-lombardia"`,
  `data-istat="03"`, `data-iso="IT-25"`, `data-area="nord|centro|sud|isole"` (Arco's
  transit-table macro-areas) and `data-name`.
* `<g id="overlay">`: empty, a place for arcs and hub markers.

There is no `<style>` element (it would apply to the whole host page once inlined). Each
shape has an inline `style` whose colours come from CSS custom properties with fallbacks (`--arco-map-sea`, `--arco-map-land`,
`--arco-map-border`, `--arco-map-land-other`, `--arco-map-border-other`). The map takes the kit
colours when it is inlined inside `.arco-app`, and switches to the night palette inside
`.arco-night`.

## Projection

Spherical Mercator on a unit sphere, cropped to lng 6.0°…19.0° E and lat 35.2°…47.4° N,
then scaled so the frame is 1000 units wide:

```
x = (lng − 6.0) · π/180 · 4407.367654852486
y = (0.941906769075 − ln(tan(π/4 + lat·π/360))) · 4407.367654852486
```

Check (`node tools/verify-map.js`): each test city projects into the region it belongs to
(point-in-polygon on the SVG paths), and all 119 Arco sites fall inside a region:

| City | lat, lng | x, y | Region hit |
|---|---|---|---|
| Monza | 45.564221, 9.292766 | 253.3, 205.1 | Lombardia |
| Roma | 41.9323, 12.6237 | 509.5, 592.0 | Lazio |
| Catania | 37.4372, 15.0375 | 695.2, 1041.6 | Sicilia |
| Cagliari | 39.2417, 8.9928 | 230.2, 864.6 | Sardegna |

## Sources and licences

* **Regions:** ISTAT, *Limiti delle unità amministrative a fini statistici*, 1 January 2026,
  as redistributed by openpolis in `geojson-italy`
  (`https://raw.githubusercontent.com/openpolis/geojson-italy/master/geojson/limits_IT_regions.geojson`).
  Licence **CC BY 4.0** (`LICENSE-CC-BY-4.0.txt`). Required attribution:
  **"Confini amministrativi: © ISTAT, CC BY 4.0 (via openpolis)"**. Show it wherever the map
  appears, for example in small text under the map or in the app's About/Credits panel.
* **Neighbouring countries:** Natural Earth 1:10m Admin 0 Countries
  (`https://www.naturalearthdata.com/`, GeoJSON from `nvkelso/natural-earth-vector`).
  **Public domain**, no attribution required (credit appreciated: "Made with Natural Earth").
* **Arco sites:** `https://www.arcospedizioni.it/filiali/` (the `queryFiliali` JSON on the page),
  read from the Wayback snapshot of 2025-12-31. Contact e-mails and phone numbers were left out.

Rebuild: `python3 -I tools/build-map.py limits_IT_regions.geojson ne_10m_admin_0_countries.geojson map/`
(standard library only). The paths are simplified with Douglas-Peucker (0.4 units for regions,
0.9 for neighbours).
