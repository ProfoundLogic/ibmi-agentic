# Arco Spedizioni brand kit (linehaul UI)

The design kit for the Arco Spedizioni linehaul screens: the Linehaul Load Builder and the
overnight Departure Schedule Board. It covers both the Italian 5250 versions and their web
edition. Colours, logo and type come from Arco's own website. Fonts, icons and the map are
open-licensed and self-hosted. There is no CDN or runtime network dependency.

![preview](preview.png)

## Contents

| Path | What |
|---|---|
| `brand.json` | Design tokens and the single source of truth: palette with provenance, semantic and domain colours, categorical and sequential chart palettes, map and timeline colours, type scale, spacing, radii, shadows, motion, contrast pairs |
| `theme.css` | CSS custom properties generated from `brand.json`, plus scoped component styles. Every selector starts with `.arco-app` |
| `logo/` | Arco's two official SVGs, unmodified, with sources and usage rules (`logo/README.md`) |
| `fonts/` | Hanken Grotesk WOFF2 (300/400/500/600/700 + variable), SIL OFL (`fonts/OFL.txt`, `fonts/README.md`) |
| `icons/` | 20 original stroke icons (CC0): individual SVGs, a `<symbol>` sprite and `icons.json` |
| `map/` | Italy regions SVG (ISTAT CC BY 4.0 + Natural Earth PD), projection JSON/JS, Arco's 119 sites, projection check |
| `glossary.md` | Italian/English terms, statuses, function keys and panel texts shared by the 5250 and web UIs |
| `preview.html`, `preview.png`, `preview-reduced-motion.png` | Specimen page that uses only the kit, rendered at 1440 px |
| `VALIDATION.md` | Contrast table, dataviz validator output, scope lint, map check, motion check |
| `tools/` | Build and check scripts (Node and Python standard library, plus fontTools for fonts and playwright-core for renders) |

## Sources

The live site `www.arcospedizioni.it` returns 403 (Azure Application Gateway) to scripted
clients, so everything was read from the Wayback Machine snapshot of **2025-12-31**:

* Theme CSS: `https://web.archive.org/web/20251231194106cs_/https://www.arcospedizioni.it/wp-content/themes/arcotheme-child/css/child-theme.min.css?ver=0.5.6`.
  Its Bootstrap `:root` gives `--primary:#4EABDD`, `--secondary:#151B42`, `--dark:#2B354F`,
  `--black:#161C2D`, `--gray:#869AB8`, `--gray-dark:#384C74`, `--light:#F9FBFD`,
  `--success:#42BA96`, `--danger:#DF4759`, `--warning:#FAD776` and `--info:#7C69EF`. The rules
  also use `#F1F4F8` (`body{border-top:2px solid #f1f4f8}`, cards), `#D9E2EF` (borders) and
  `#506690` (muted text). Other values: body `color:#161c2d`, font `'HK Grotesk Pro'`, headings
  weight 400 with line-height 1 and `letter-spacing:-.01em`, radius `.375rem`/`1rem`, shadows
  `rgba(22,28,45,.1)`, transitions `.15s/.2s ease-in-out`.
* Logo SVGs: `…/wp-content/themes/arcotheme-child/assets/logo-arco-spedizioni.svg` (swoosh
  `#4eabdd`, wordmark `#151c42`) and `…/logo-arco-spedizioni-footer.svg` (white).
* Page renders of `/`, `/servizi/` and `/azienda/` in headless Chromium, used to capture how
  Arco applies the brand. A 6 px sky band crowns every page. The header is white with the
  colour logo on the left. Headings are large and light. White cards on a pale ground carry
  soft ink shadows and a round navy icon chip top-right. Primary buttons are sky; navy is for
  "Area Clienti". Sky bands have a diagonal edge, and the footer is sky with a navy top strip,
  the white logo and "Everywhere with care".
* Wording: `/servizi/trasporto-nazionale/`, `/servizi/tempi-di-consegna/`,
  `/soluzioni-dedicate/merci-pericolose/`, `/soluzioni-dedicate/vino-olio-e-haccp/`, `/azienda/`,
  `/calendario-blocchi/`, `/magazine/informativa-viabilita-e-fermi-di-linea/` and `/en/` (see
  `glossary.md`).
* Network: `/filiali/` embeds `var queryFiliali = [...]`, 119 sites with coordinates
  (`map/arco-sites.json`).

Every colour in `brand.json` has `origin: "arco"` (with the CSS it came from) or
`origin: "derived"` (with how it was derived). Derived values exist only where Arco's colour
fails WCAG AA for its role, or for chart and domain roles the site doesn't have.

## Licences

| Asset | Licence | Notes |
|---|---|---|
| Arco logo, colours, wording | © Arco Spedizioni S.p.A., trademarks | Used for this Arco demo only, logo unmodified |
| Hanken Grotesk | SIL Open Font License 1.1 | `fonts/OFL.txt`, no Reserved Font Name. Open substitute for the commercial HK Grotesk Pro |
| Icons | CC0 1.0 (original drawings) | `icons/LICENSE.txt` |
| Region boundaries | ISTAT, CC BY 4.0 (via openpolis/geojson-italy) | **Attribution required wherever the map is shown:** "Confini amministrativi: © ISTAT, CC BY 4.0 (via openpolis)". See `map/LICENSE-CC-BY-4.0.txt` |
| Neighbouring countries | Natural Earth, public domain | |
| Branch list | Arco's public website | Contact e-mails and phones dropped |

## How to use the kit

### In a web page (Node.js web edition or an EJS screen)

```html
<link rel="stylesheet" href="/brand/theme.css">   <!-- fonts/ must sit next to theme.css -->
…
<div class="arco-app">                              <!-- everything inside gets the kit -->
  <header class="arco-header">
    <img class="arco-header__logo arco-header__logo--day" src="/brand/logo/logo-arco-spedizioni.svg" alt="Arco Spedizioni">
    <img class="arco-header__logo arco-header__logo--night" src="/brand/logo/logo-arco-spedizioni-footer.svg" alt="Arco Spedizioni">
    <span class="arco-header__divider"></span>
    <h1 class="arco-header__title">Composizione viaggi di linea<span class="arco-header__sub">Hub Monza</span></h1>
  </header>
  …
  <div class="arco-fkeys">
    <button class="arco-btn arco-btn--ghost"><kbd class="arco-key">F3</kbd>Fine</button>
    <button class="arco-btn"><kbd class="arco-key">F10</kbd>Conferma</button>
  </div>
</div>
```

* **Scope.** Put `class="arco-app"` on the outermost element. The kit styles nothing outside
  it: no `html`/`body`/`*` rules, no universal descendants (`.arco-app *`), no reset, no
  `position:fixed`, no `vh` units. Box-sizing, focus rings and reduced motion apply to kit
  components (`[class*="arco-"]`) and form controls only, so host widgets placed inside the
  wrapper are left alone. A guard
  neutralises the Genie skin's `[id="5250"] div {z-index:10; white-space:nowrap; padding:1px}`
  inside the kit. Because of that guard, don't put `z-index` or `white-space:nowrap` on a
  `<div>` component. Use a span or button, or a selector of higher specificity.
* **Night surface.** Add `arco-night` to any panel (or to the wrapper) to get the navy board
  palette. Text, surface, field and hover tokens switch, and so do every semantic/domain `-text`
  and `-tint` token and the categorical steps. Fields, non-solid badges and message bars stay
  AA without extra classes (checked by `check-contrast.js`). The header bar switches too: under
  `arco-night` its surface becomes navy (`--arco-surface-header` takes `surface.nightHeader`),
  the title white and the subtitle and metadata `text.onNavyMuted`. Put both logos in the
  header as above. The colour logo (`--day`) shows on the white header and the white footer
  logo (`--night`) on the navy one. `arco-header--night` gives the same navy header on an
  otherwise light screen, and it carries the whole night token set, so anything placed in
  it (a quiet action, a ghost button, the language switch, plain text) gets its night colours:
  ghost buttons go transparent with a white label and hover to the raised navy (13.97:1). The danger button hovers to a solid darker red
  (`--arco-danger-fill-hover`, white label 7.06:1) in both modes. No `filter` is used, so the
  painted colour is the token colour. The quiet button has no fill of its own, so its key cap
  is a solid chip (`--arco-keycap-quiet` / `--arco-keycap-quiet-text`: white on sky-ink 5.07:1,
  navy on sky 6.46:1 under `arco-night`), at rest and on hover.
* **Fixed light surfaces.** Anything that must stay light on a night screen pairs its own
  foreground with it. `arco-band` (sky, ramp and white) sets navy for every text role on its
  gradient. Inside `arco-night` it also puts back the light value of every night-switched
  token, so badges, buttons and messages nested in a band keep their own light colour pairs.
  Map labels draw on a halo in `--arco-surface-card`, which switches with the label fill.
  Disabled buttons look disabled in every variant and mode: the disabled rule comes last and
  outranks the variant, hover and night rules. Fields show a 2 px `text-link` outline on focus,
  so the focus change is visible on an invalid field too.
  Every component that paints a background also sets its own text colour (header, language
  switch, F-key bar, card, KPI, table wrap, message tones, readonly field, key caps, timeline,
  floor), so plain text dropped into one never inherits an ink meant for another surface.
  Inputs and textareas style their own placeholder (`text-secondary`); the browser's grey is
  3.95:1 on a night field. Inside a message bar, links, quiet buttons and focus rings take the
  message's own ink (white on the solid danger bar), because sky-ink is 4.27:1 on the danger
  tint. Page furniture of your own should use `--arco-surface-card` /
  `--arco-surface-page` rather than `--arco-white`, so it switches with its text.
  `tools/check-rendered.js` measures the whole page with `arco-night` on the outer wrapper to
  catch the cases that don't.
* **Tokens.** Use `var(--arco-…)`, never raw hex. Names follow `brand.json`: `--arco-sky`,
  `--arco-text-secondary`, `--arco-adr`, `--arco-adr-text`, `--arco-adr-tint`,
  `--arco-adr-fill`, `--arco-adr-on`, `--arco-cat-1…8`, `--arco-seq-100…700`, `--arco-fs-lg`,
  `--arco-space-5`, `--arco-dur-base`, `--arco-ease-emphasized` and so on.
* **Components:** `arco-header`, `arco-lang`, `arco-btn` (`--secondary`, `--ghost`, `--danger`,
  `--quiet`, `--sm`) with `arco-key`, `arco-fkeys`, `arco-card` (`--flat`, `--feature`),
  `arco-chip-icon`, `arco-band`, `arco-kpi`, `arco-meter`, `arco-gauge` (`--warning`,
  `--danger`, `--adr`, `--sm`), `arco-table` (inside `arco-table-wrap`; `arco-num`, `arco-code`,
  `arco-opt`, `is-selected`/`aria-selected`), `arco-badge` (`--ok`, `--warning`, `--danger`,
  `--info`, `--standard`, `--adr`, `--haccp`, `--wine`, `--express`, `--fix`, plus `--solid`
  and `--pill`), `arco-adr-plate`, `arco-legend`/`arco-swatch`, `arco-field`/`arco-label`/
  `arco-input`/`arco-select`/`arco-hint`/`arco-error`, `arco-msg` (`--ok`, `--warning`,
  `--danger`, and `--solid` with `--danger`), `arco-board`/`arco-flap`/`arco-countdown`, `arco-map`, `arco-floor`,
  `arco-timeline`. `preview.html` shows each one with real markup.
* **Values on components.** Gauges and meters take `style="--arco-value: 72"` (0-100). Floor
  positions use `arco-floor__pos--adr|haccp|wine|standard|empty`. Timeline segments take
  `--from`/`--to` (percent of the window), and the now-line takes `--at`.
* **Icons.** Inline `icons/arco-icons.svg` once at the top of the page, then
  `<svg class="arco-icon"><use href="#arco-i-truck"/></svg>`. Or take the markup from
  `icons/icons.json` (each entry has `it`, `en` and `svg`). Icons use `currentColor`.
* **Map.** Inline `map/italy.svg` (an `<img>` can't take an overlay or CSS variables). The SVG
  has no `<style>` element, so inlining it adds no document-level rules; its shapes read
  `--arco-map-*` through inline styles. Load
  `map/projection.js` and draw into `<g id="overlay">`:
  `const p = ArcoMap.project(lat, lng)`, then `ArcoMap.arc(a, b)` for a line. Show the ISTAT
  attribution near the map.
* **Colour rules.** These come from the dataviz method; `VALIDATION.md` has the evidence.
  * Lines and hubs take categorical slots **in order** and never cycle. A 9th line becomes
    "Altro".
  * On the map, only slots 1-3 get colour; every other line uses `--arco-cat-other`.
  * Utilisation uses the single-hue `--arco-seq-*` ramp.
  * Limits (≥ 95 %, legal maxima) switch to warning or danger **with an icon and a word**.
  * Status, ADR, HACCP and wine are never shown by colour alone. Always add the badge text or
    pictogram.
  * Text uses text tokens, never a series colour.
* **Motion.** All durations are tokens. Under `prefers-reduced-motion: reduce` (or
  `data-motion="reduce"` on the wrapper) they become 0 ms and all animations and transitions
  stop. Never hard-code a duration in JS. Read `getComputedStyle(el).getPropertyValue('--arco-dur-…')`
  so scripted animation (split-flap cycling, pallet fill, arcs) stops too.
* **Language.** Italian is the default and English is the switch (`arco-lang`). Take labels
  from `glossary.md`, and format numbers with `Intl.NumberFormat('it-IT')`.

### On the 5250 screens

The 5250 screens can't use colour tokens, but they share the wording. Take headings, column
headings, statuses, option texts and function-key texts from `glossary.md`. It uses the
IBM i Italian panel wording where it exists (`F3=Fine`, `F4=Richiesta`, `F17=Inizio`,
`F18=Fine`, `F24=Altri tasti`, `Immettere le opzioni e premere Invio.`, `Altro`) and the
labels this project asked for on three keys: `F5=Aggiorna`, `F12=Annulla` and `F10=Conferma`.
Those three are application labels. IBM's own panels say `F5=Rivisualizzazione` and
`F12=Annullamento`. The glossary's Source column and its citations say which is which.

## Rebuilding and checking

```sh
node tools/build-theme.js            # brand.json -> token block in theme.css (--check to verify only)
node tools/build-icons.js            # icon definitions -> icons/*.svg, sprite, icons.json
node tools/build-preview.js          # template + kit data -> preview.html
python3 -I tools/build-map.py <ISTAT regions geojson> <Natural Earth admin0 geojson> map/
python -I tools/build-fonts.py HankenGrotesk[wght].ttf fonts/   # needs fonttools + brotli

node tools/check-theme.js            # scope lint (also tools/grep-scope.sh)
node tools/check-contrast.js         # WCAG pairs, resolved from the brand.json tokens (--md, --self-test)
PLAYWRIGHT_CORE=… CHROMIUM=… node tools/check-rendered.js   # every painted text, hover, focus ring and logo in preview.html, six modes
node tools/verify-map.js             # projection check, writes map/verify.html
tools/validate-palettes.sh <dataviz>/scripts/validate_palette.js
PLAYWRIGHT_CORE=… CHROMIUM=… node tools/render.js preview.html preview.png 1440 [selector] [reduce]
```

To change a colour, edit `brand.json`, then run `build-theme.js`, `check-contrast.js`,
`validate-palettes.sh` and `build-preview.js` in that order, then `check-rendered.js`.
`check-rendered.js` loads `preview.html` in six modes: light, `arco-night` on the outer
wrapper, both again inside a mock Genie host page, and both under `prefers-color-scheme: dark`.
In each mode it measures every visible text node and form-control value at rest. It repeats
the measurement under `:hover` for every element a `:hover` rule in `theme.css` applies to,
checks that focus visibly changes every control (the changed perimeter pixels must differ
3:1 from their unfocused colour), checks that disabled buttons differ from their enabled twins
and that header logos are at least 24 px high, and measures halo text (map labels) glyph by
glyph against the halo painted under it. Backgrounds are read from screenshot pixels, so gradients and translucent
layers count as painted. The preview's "Stati e varianti" block, and its copy inside the night
panel, render every variant class in `theme.css`, so every variant gets measured. Its last
group places, in every component that paints a background, a bare text child, an empty input
and an empty textarea showing their placeholders, and all five enabled button variants; the
check fails any component where one of these is missing or was not measured at rest, under
`:hover` and as a focus ring. When you add a variant or a component with a background, add it
to `states()` in `tools/build-preview.js` (the `ctxs` list for a component).
`validate-palettes.sh` fails unless all 8 required palettes produced a complete passing
report, so a validator that never ran can't pass.
Re-render the PNGs afterwards. `contrastPairs` in `brand.json` names tokens
(`["text.primary", "surface.card", …]`), not colours, so a token edit is re-tested
everywhere it is used. `check-contrast.js --self-test` sets body text to white in memory and
passes only if the white-card pair then fails.
