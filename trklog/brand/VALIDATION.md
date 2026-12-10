# Validation record

Generated 2026-12-07. Re-run any section with the command shown. All of them except the
palette validator use only Node and Python from this kit.

## 1. Text and UI contrast (WCAG 2.1 AA)

`node tools/check-contrast.js --md`. It checks every pair in `brand.json` → `contrastPairs`.
Those pairs name **tokens**, not colours (`["text.primary", "surface.card", "body copy on card", 4.5]`),
and the checker resolves each one from the current `brand.json` values on every run, so a token
edit is re-tested everywhere the token is used. It also derives pairs from the tokens so an
edit can't silently break them:

* the text-on-tint, label-on-fill and (where there is one) label-on-hover-fill pair of every
  semantic and domain token;
* every **night-surface** pair: primary and secondary text on navy, raised panel, field, row
  hover and the night header bar, plus each token's night text on its night tint, navy and
  raised panel, and white message text on each night tint;
* every **F-key cap**: the keycap `rgba()` composited over each button fill, at rest and on
  hover.

The threshold is 4.5:1 for text and 3:1 for non-text UI (borders, focus ring).

| Role | Foreground | Background | Ratio | Needs | Result | Use |
|---|---|---|---|---|---|---|
| text.primary (text.primary on surface.card) | `#161C2D` | `#FFFFFF` | 16.96:1 | 4.5:1 | PASS | body copy on card |
| text.primary (text.primary on surface.page) | `#161C2D` | `#F9FBFD` | 16.35:1 | 4.5:1 | PASS | body copy on page |
| text.primary (text.primary on surface.sunken) | `#161C2D` | `#F1F4F8` | 15.37:1 | 4.5:1 | PASS | body copy on sunken / table header |
| text.heading (text.heading on surface.card) | `#151B42` | `#FFFFFF` | 16.57:1 | 4.5:1 | PASS | headings on card |
| text.heading (text.heading on surface.sunken) | `#151B42` | `#F1F4F8` | 15.02:1 | 4.5:1 | PASS | headings on sunken |
| text.secondary (text.secondary on surface.card) | `#506690` | `#FFFFFF` | 5.76:1 | 4.5:1 | PASS | secondary copy on card |
| text.secondary (text.secondary on surface.page) | `#506690` | `#F9FBFD` | 5.56:1 | 4.5:1 | PASS | secondary copy on page |
| text.secondary (text.secondary on surface.sunken) | `#506690` | `#F1F4F8` | 5.22:1 | 4.5:1 | PASS | secondary copy on sunken |
| text.strong (text.strong on surface.sunken) | `#384C74` | `#F1F4F8` | 7.76:1 | 4.5:1 | PASS | column headers |
| text.link (text.link on surface.card) | `#0776A5` | `#FFFFFF` | 5.07:1 | 4.5:1 | PASS | links on card |
| text.link (text.link on surface.page) | `#0776A5` | `#F9FBFD` | 4.89:1 | 4.5:1 | PASS | links on page |
| text.link (text.link on surface.selected) | `#0776A5` | `#E8F4FB` | 4.53:1 | 4.5:1 | PASS | links / info text on sky tint (selected row, info message) |
| header.title (text.heading on surface.header) | `#151B42` | `#FFFFFF` | 16.57:1 | 4.5:1 | PASS | header title on the header bar |
| header.sub (text.secondary on surface.header) | `#506690` | `#FFFFFF` | 5.76:1 | 4.5:1 | PASS | header subtitle and metadata on the header bar |
| header.title (night) (text.onNavy on surface.nightHeader) | `#FFFFFF` | `#151B42` | 16.57:1 | 4.5:1 | PASS | header title when .arco-night is on the wrapper |
| header.sub (night) (text.onNavyMuted on surface.nightHeader) | `#A9B6D3` | `#151B42` | 8.14:1 | 4.5:1 | PASS | header subtitle and metadata when .arco-night is on the wrapper |
| text.onSky (text.onSky on brand.sky) | `#151B42` | `#4EABDD` | 6.46:1 | 4.5:1 | PASS | primary button label |
| text.onSky (text.onSky on derived.skyHover) | `#151B42` | `#3E9DD2` | 5.49:1 | 4.5:1 | PASS | primary button label, hover |
| text.onNavy (text.onNavy on brand.navy) | `#FFFFFF` | `#151B42` | 16.57:1 | 4.5:1 | PASS | secondary button / header band / board |
| text.onNavy (text.onNavy on brand.dark) | `#FFFFFF` | `#2B354F` | 12.17:1 | 4.5:1 | PASS | dark button hover |
| text.onNavyMuted (text.onNavyMuted on surface.night) | `#A9B6D3` | `#151B42` | 8.14:1 | 4.5:1 | PASS | muted text on board |
| text.onNavyMuted (text.onNavyMuted on surface.nightRaised) | `#A9B6D3` | `#1F2858` | 6.87:1 | 4.5:1 | PASS | muted text on raised board panel |
| board.sky (brand.sky on surface.night) | `#4EABDD` | `#151B42` | 6.46:1 | 4.5:1 | PASS | sky text on board |
| board.sky (brand.sky on surface.nightRaised) | `#4EABDD` | `#1F2858` | 5.45:1 | 4.5:1 | PASS | sky text on raised board panel |
| board.flap (text.onNavy on surface.nightTile) | `#FFFFFF` | `#0E1330` | 18.19:1 | 4.5:1 | PASS | split-flap characters |
| board.flapAmber (semantic.warning.base on surface.nightTile) | `#FAD776` | `#0E1330` | 13.03:1 | 4.5:1 | PASS | split-flap delayed / closing |
| board.ok (semantic.ok.night on surface.night) | `#42BA96` | `#151B42` | 6.86:1 | 4.5:1 | PASS | on-time countdown on board |
| board.closing (semantic.warning.night on surface.night) | `#FAD776` | `#151B42` | 11.87:1 | 4.5:1 | PASS | closing countdown on board |
| board.danger (semantic.danger.night on surface.night) | `#F06E77` | `#151B42` | 5.68:1 | 4.5:1 | PASS | late / missed countdown on board |
| ok.text (semantic.ok.text on surface.card) | `#077E61` | `#FFFFFF` | 5.04:1 | 4.5:1 | PASS | ok text |
| warning.text (semantic.warning.text on surface.card) | `#896C01` | `#FFFFFF` | 4.99:1 | 4.5:1 | PASS | warning text |
| danger.text (semantic.danger.text on surface.card) | `#C62D45` | `#FFFFFF` | 5.44:1 | 4.5:1 | PASS | error text |
| danger.fillHover (semantic.danger.onFill on semantic.danger.fillHover) | `#FFFFFF` | `#A82439` | 7.06:1 | 4.5:1 | PASS | danger button label, hover (light and night) |
| adr.text (domain.adr.text on surface.card) | `#A65C03` | `#FFFFFF` | 5.06:1 | 4.5:1 | PASS | ADR text |
| haccp.text (domain.haccp.text on surface.card) | `#067A62` | `#FFFFFF` | 5.29:1 | 4.5:1 | PASS | HACCP text |
| wine.text (domain.wine.text on surface.card) | `#8E2346` | `#FFFFFF` | 8.47:1 | 4.5:1 | PASS | wine text |
| fix.text (domain.fix.text on surface.card) | `#6B56DB` | `#FFFFFF` | 5.28:1 | 4.5:1 | PASS | fix text |
| empty.text (domain.empty.text on surface.sunken) | `#506690` | `#F1F4F8` | 5.22:1 | 4.5:1 | PASS | free pallet position label |
| ui.inputBorder (derived.inputBorder on surface.field) | `#7A8FB0` | `#FFFFFF` | 3.29:1 | 3:1 | PASS | form field border (non-text, 1.4.11) |
| ui.focus (text.link on surface.card) | `#0776A5` | `#FFFFFF` | 5.07:1 | 3:1 | PASS | focus outline (non-text, 1.4.11) |
| ui.sky (brand.sky on brand.navy) | `#4EABDD` | `#151B42` | 6.46:1 | 3:1 | PASS | sky accent on navy (non-text) |
| ok.text/tint | `#077E61` | `#E6F6F1` | 4.52:1 | 4.5:1 | PASS | semantic ok: badge text on tint |
| ok.onFill/fill | `#161C2D` | `#42BA96` | 7.02:1 | 4.5:1 | PASS | semantic ok: label on solid fill |
| warning.text/tint | `#896C01` | `#FEFAED` | 4.78:1 | 4.5:1 | PASS | semantic warning: badge text on tint |
| warning.onFill/fill | `#161C2D` | `#FAD776` | 12.15:1 | 4.5:1 | PASS | semantic warning: label on solid fill |
| danger.text/tint | `#C62D45` | `#FBE7E9` | 4.58:1 | 4.5:1 | PASS | semantic danger: badge text on tint |
| danger.onFill/fill | `#FFFFFF` | `#C62D45` | 5.44:1 | 4.5:1 | PASS | semantic danger: label on solid fill |
| adr.text/tint | `#A65C03` | `#FDF0E1` | 4.51:1 | 4.5:1 | PASS | domain adr: badge text on tint |
| adr.onFill/fill | `#161C2D` | `#F08A1C` | 6.75:1 | 4.5:1 | PASS | domain adr: label on solid fill |
| haccp.text/tint | `#067A62` | `#E0F1EE` | 4.53:1 | 4.5:1 | PASS | domain haccp: badge text on tint |
| haccp.onFill/fill | `#161C2D` | `#13967A` | 4.58:1 | 4.5:1 | PASS | domain haccp: label on solid fill |
| wine.text/tint | `#8E2346` | `#F0E2E7` | 6.75:1 | 4.5:1 | PASS | domain wine: badge text on tint |
| wine.onFill/fill | `#FFFFFF` | `#8E2346` | 8.47:1 | 4.5:1 | PASS | domain wine: label on solid fill |
| express.text/tint | `#151B42` | `#E1E1E6` | 12.72:1 | 4.5:1 | PASS | domain express: badge text on tint |
| fix.text/tint | `#6B56DB` | `#EEECFD` | 4.54:1 | 4.5:1 | PASS | domain fix: badge text on tint |
| fix.onFill/fill | `#FFFFFF` | `#6B56DB` | 5.28:1 | 4.5:1 | PASS | domain fix: label on solid fill |
| night text.primary | `#FFFFFF` | `#1F2858` | 13.97:1 | 4.5:1 | PASS | night: primary text on raised panel |
| night text.secondary | `#A9B6D3` | `#0E1330` | 8.94:1 | 4.5:1 | PASS | night: secondary text on field |
| night text.primary | `#FFFFFF` | `#283266` | 12.08:1 | 4.5:1 | PASS | night: primary text on row hover |
| night text.secondary | `#A9B6D3` | `#283266` | 5.94:1 | 4.5:1 | PASS | night: secondary text on row hover |
| night ok.text | `#42BA96` | `#1F3E54` | 4.64:1 | 4.5:1 | PASS | night semantic ok: text on its night tint (badge, message bar) |
| night ok.text | `#42BA96` | `#1F2858` | 5.79:1 | 4.5:1 | PASS | night semantic ok: text on raised panel |
| night ok.tint | `#FFFFFF` | `#1F3E54` | 11.20:1 | 4.5:1 | PASS | night semantic ok: message text on night tint |
| night warning.text | `#FAD776` | `#47444D` | 6.83:1 | 4.5:1 | PASS | night semantic warning: text on its night tint (badge, message bar) |
| night warning.text | `#FAD776` | `#1F2858` | 10.01:1 | 4.5:1 | PASS | night semantic warning: text on raised panel |
| night warning.tint | `#FFFFFF` | `#47444D` | 9.54:1 | 4.5:1 | PASS | night semantic warning: message text on night tint |
| night danger.text | `#F06E77` | `#412547` | 4.56:1 | 4.5:1 | PASS | night semantic danger: text on its night tint (badge, message bar) |
| night danger.text | `#F06E77` | `#1F2858` | 4.79:1 | 4.5:1 | PASS | night semantic danger: text on raised panel |
| night danger.tint | `#FFFFFF` | `#412547` | 13.29:1 | 4.5:1 | PASS | night semantic danger: message text on night tint |
| night info.text | `#51AEE0` | `#223B64` | 4.52:1 | 4.5:1 | PASS | night semantic info: text on its night tint (badge, message bar) |
| night info.text | `#51AEE0` | `#151B42` | 6.69:1 | 4.5:1 | PASS | night semantic info: text on navy |
| night info.text | `#51AEE0` | `#1F2858` | 5.64:1 | 4.5:1 | PASS | night semantic info: text on raised panel |
| night info.tint | `#FFFFFF` | `#223B64` | 11.18:1 | 4.5:1 | PASS | night semantic info: message text on night tint |
| night adr.text | `#EE8B24` | `#45333A` | 4.67:1 | 4.5:1 | PASS | night domain adr: text on its night tint (badge, message bar) |
| night adr.text | `#EE8B24` | `#151B42` | 6.59:1 | 4.5:1 | PASS | night domain adr: text on navy |
| night adr.text | `#EE8B24` | `#1F2858` | 5.56:1 | 4.5:1 | PASS | night domain adr: text on raised panel |
| night adr.tint | `#FFFFFF` | `#45333A` | 11.75:1 | 4.5:1 | PASS | night domain adr: message text on night tint |
| night haccp.text | `#39AD90` | `#15364E` | 4.52:1 | 4.5:1 | PASS | night domain haccp: text on its night tint (badge, message bar) |
| night haccp.text | `#39AD90` | `#151B42` | 5.96:1 | 4.5:1 | PASS | night domain haccp: text on navy |
| night haccp.text | `#39AD90` | `#1F2858` | 5.03:1 | 4.5:1 | PASS | night domain haccp: text on raised panel |
| night haccp.tint | `#FFFFFF` | `#15364E` | 12.58:1 | 4.5:1 | PASS | night domain haccp: message text on night tint |
| night wine.text | `#E06E8B` | `#301D43` | 4.90:1 | 4.5:1 | PASS | night domain wine: text on its night tint (badge, message bar) |
| night wine.text | `#E06E8B` | `#151B42` | 5.34:1 | 4.5:1 | PASS | night domain wine: text on navy |
| night wine.text | `#E06E8B` | `#1F2858` | 4.51:1 | 4.5:1 | PASS | night domain wine: text on raised panel |
| night wine.tint | `#FFFFFF` | `#301D43` | 15.19:1 | 4.5:1 | PASS | night domain wine: message text on night tint |
| night express.text | `#FFFFFF` | `#2B3466` | 11.76:1 | 4.5:1 | PASS | night domain express: text on its night tint (badge, message bar) |
| night fix.text | `#988EFD` | `#2C2C68` | 4.57:1 | 4.5:1 | PASS | night domain fix: text on its night tint (badge, message bar) |
| night fix.text | `#988EFD` | `#151B42` | 6.01:1 | 4.5:1 | PASS | night domain fix: text on navy |
| night fix.text | `#988EFD` | `#1F2858` | 5.07:1 | 4.5:1 | PASS | night domain fix: text on raised panel |
| night fix.tint | `#FFFFFF` | `#2C2C68` | 12.60:1 | 4.5:1 | PASS | night domain fix: message text on night tint |
| keycap | `#151B42` | `#499FD1` | 5.65:1 | 4.5:1 | PASS | F-key cap in primary button (rgba(21,27,66,.08) over #4EABDD) |
| keycap | `#151B42` | `#3B93C6` | 4.87:1 | 4.5:1 | PASS | F-key cap in primary button, hover (rgba(21,27,66,.08) over #3E9DD2) |
| keycap | `#FFFFFF` | `#3F4464` | 9.45:1 | 4.5:1 | PASS | F-key cap in secondary button (rgba(255,255,255,.18) over #151B42) |
| keycap | `#FFFFFF` | `#51596F` | 6.98:1 | 4.5:1 | PASS | F-key cap in secondary button, hover (rgba(255,255,255,.18) over #2B354F) |
| keycap | `#FFFFFF` | `#952234` | 8.21:1 | 4.5:1 | PASS | F-key cap in danger button (rgba(0,0,0,.25) over #C62D45) |
| keycap | `#FFFFFF` | `#7E1B2B` | 10.10:1 | 4.5:1 | PASS | F-key cap in danger button, hover (light and night) (rgba(0,0,0,.25) over #A82439) |
| keycap.quiet | `#FFFFFF` | `#0776A5` | 5.07:1 | 4.5:1 | PASS | F-key cap in quiet button, at rest and on hover |

97 pairs checked, 0 failing

**Negative test.** `node tools/check-contrast.js --self-test` sets `text.primary` to `#FFFFFF`
in memory and passes only if the checker then reports body copy on the white card as a failure.
The same result came from editing `brand.json` itself (then restoring it): 3 pairs failed
(`#FFFFFF` on card 1.00:1, page 1.04:1, sunken 1.10:1) and the checker exited 1.

```
SELF-TEST PASS: white body text on the white card is reported as a failure
```

### 1a. Painted colours in the browser, every mode and state

`PLAYWRIGHT_CORE=… CHROMIUM=… node tools/check-rendered.js` loads `preview.html` in headless
Chromium in six modes:

* light page;
* `arco-night` on the outer wrapper (`#top.arco-app`);
* both of those inside a mock Genie host page (hostile `html`/`body`/`*` rules and the
  `[id="5250"] div` rule);
* both of those again under `prefers-color-scheme: dark`, which the kit deliberately ignores.

The preview carries `arco-night` on inner panels too (the board, and the night panel with its
own copy of the states block) plus an `arco-header--night` on a light screen, so those are
measured in every mode. In each mode it checks:

1. **Every visible text node, form-control value and placeholder at rest.** Nothing is
   curated: it walks the whole page.
2. **The same under `:hover`**, for every element a `:hover` rule in `theme.css` applies to.
   The selectors are read from the stylesheet, so a new hover rule is covered automatically.
3. **The keyboard focus indicator of every focusable control.** The check screenshots the
   control focused and blurred. Around the whole perimeter (3 points per side, from 2 px inside
   the border box to 6 px outside), the pixels that focus changed must differ 3:1 from their
   unfocused colour. A border that focus does not change (an invalid field) is not a ring.
4. **Header logo height**: every visible header logo is at least 24 px high.
5. **Disabled vs enabled**: every disabled or `aria-disabled` button must differ in computed
   background, text or border colour from an enabled button with the same classes in the same
   panel.
6. **Coverage per component**: every component that paints its own background (headers, band,
   cards, KPI, F-key bar, table wrap and each message tone, in the light copy and in the copy
   inside the night panel: 26 per mode) must have had all of these measured and passing: its
   bare text child at rest, the placeholder of an empty input and of an empty textarea at rest,
   both fields' focus rings, and each of the five enabled button variants at rest, under
   `:hover` and as a focus ring (20 required checks per component). A specimen that is missing
   or was never measured fails; it is not skipped.

SVG text drawn over a halo (`paint-order: stroke`, the map labels) is measured glyph pixel by
glyph pixel. The pixels that change when the fill is made transparent are the glyph, and the
halo painted under each one is its background (5th percentile of the glyph pixels).

The foreground is the computed colour times ancestor opacity. The background is read from
screenshot pixels taken with all text made transparent, sampled on a 7×3 grid over each line
box, and the worst sample counts. So gradients (hero, band) and translucent key caps are
measured as painted. A CSS `filter` on an element or an ancestor fails it. The thresholds are
4.5:1, or 3:1 for large text. Text in a disabled or `aria-disabled` control is listed as
EXEMPT (86 items per mode; WCAG 1.4.3 sets no minimum for inactive controls).

The preview's **"Stati e varianti"** block, and its copy inside the night panel, render every
variant class `theme.css` defines:
* every button variant, normal and `--sm`, each with a key cap, plus a disabled and an
  `aria-disabled` row;
* every badge tone as tint, `--solid`, `--pill` and `--pill --solid`;
* every message;
* fields with value, placeholder, readonly, disabled, invalid, select, a textarea with a value
  and an empty textarea with a placeholder;
* tables with `is-selected`/`aria-selected` rows, links, `--zebra --dense`;
* the band, `card--flat`, `chip-icon--sky`, `gauge--sm`, `meter--warning/--danger`,
  `flap--sky`, `icon--lg`, the timeline rest segment and `arco-header--night` (with plain text,
  an F12 ghost button, a quiet button and the language switch);
* a component matrix: each background-painting component holding a classless
  `<span>Hub Monza</span>`, an empty input and an empty textarea with placeholders, and all five
  enabled button variants with key caps.

The timeline, the trailer floor and the language switch set their own text colour too, but
are not in the matrix: the timeline is `role="img"` with no text, the floor holds only
position cells with their own colour pairs, and the switch holds only its own buttons.

A comparison of the class list in `theme.css` with `preview.html` finds no variant left
unrendered.

```text
light page: 2059 checks (1265 text at rest, 465 under :hover on 221 targets, 278 focus rings, 21 disabled/enabled pairs, 4 logos, 26 components covered), 0 failing, 86 exempt
arco-night on the outer wrapper: 2059 checks (1265 text at rest, 465 under :hover on 221 targets, 278 focus rings, 21 disabled/enabled pairs, 4 logos, 26 components covered), 0 failing, 86 exempt
Genie host, light: 2059 checks (1265 text at rest, 465 under :hover on 221 targets, 278 focus rings, 21 disabled/enabled pairs, 4 logos, 26 components covered), 0 failing, 86 exempt
Genie host, arco-night on the outer wrapper: 2059 checks (1265 text at rest, 465 under :hover on 221 targets, 278 focus rings, 21 disabled/enabled pairs, 4 logos, 26 components covered), 0 failing, 86 exempt
prefers-color-scheme: dark, light page: 2059 checks (1265 text at rest, 465 under :hover on 221 targets, 278 focus rings, 21 disabled/enabled pairs, 4 logos, 26 components covered), 0 failing, 86 exempt
prefers-color-scheme: dark, arco-night on the outer wrapper: 2059 checks (1265 text at rest, 465 under :hover on 221 targets, 278 focus rings, 21 disabled/enabled pairs, 4 logos, 26 components covered), 0 failing, 86 exempt

0 failing in total
```

12,354 checks over the six modes (16 min 52 s).

Hover targets read from theme.css: .arco-app a | .arco-app .arco-btn | .arco-app .arco-btn--secondary | .arco-app .arco-btn--ghost | .arco-app .arco-btn--danger | .arco-app .arco-btn--quiet | .arco-app .arco-night .arco-btn--ghost | .arco-app.arco-night .arco-btn--ghost | .arco-app .arco-header--night .arco-btn--ghost | .arco-app .arco-table tbody tr | .arco-app .arco-msg--solid.arco-msg--danger .arco-btn--quiet

Named combinations (worst text item each; light page and night on the outer wrapper; the
Genie-host and dark-scheme modes give the same numbers):

```text
PASS  worst  5.07:1  #FFFFFF on #0776A5  light page | quiet F-key cap, light F-key bar, rest (1 text items)
PASS  worst  5.07:1  #FFFFFF on #0776A5  light page | quiet F-key cap, light F-key bar, hover (1 text items)
PASS  worst  5.07:1  #FFFFFF on #0776A5  light page | quiet F-key cap, states block, rest (4 text items)
PASS  worst  5.07:1  #FFFFFF on #0776A5  light page | quiet F-key cap, states block, hover (4 text items)
PASS  worst  6.46:1  #151B42 on #4EABDD  light page | quiet F-key cap, night panel, rest (3 text items)
PASS  worst  6.46:1  #151B42 on #4EABDD  light page | quiet F-key cap, night panel, hover (3 text items)
PASS  worst 16.57:1  #151B42 on #FFFFFF  light page | hero title, rest (1 text items)
PASS  worst  5.76:1  #506690 on #FFFFFF  light page | hero copy, rest (3 text items)
PASS  worst  5.76:1  #506690 on #FFFFFF  light page | swatch captions, rest (56 text items)
PASS  worst  5.76:1  #506690 on #FFFFFF  light page | icon captions, rest (60 text items)
PASS  worst  5.76:1  #506690 on #FFFFFF  light page | map legend, rest (7 text items)
PASS  worst  5.76:1  #506690 on #FFFFFF  light page | page header title/sub/meta, rest (6 text items)
PASS  worst  8.14:1  #A9B6D3 on #151B42  light page | night panel header, rest (6 text items)
PASS  worst  8.14:1  #A9B6D3 on #151B42  light page | arco-header--night on light screen, rest (6 text items)
PASS  worst  6.55:1  #151B42 on #51ACDE  light page | band (fixed light surface), rest (6 text items)
PASS  worst  7.09:1  #151B42 on #61B2E3  light page | band (fixed light surface), hover (2 text items)
PASS  worst  5.44:1  #FFFFFF on #C62D45  light page | danger button, rest (12 text items)
PASS  worst  7.06:1  #FFFFFF on #A82439  light page | danger button, hover (12 text items)
PASS  worst  6.46:1  #151B42 on #4EABDD  arco-night on the outer wrapper | quiet F-key cap, light F-key bar, rest (1 text items)
PASS  worst  6.46:1  #151B42 on #4EABDD  arco-night on the outer wrapper | quiet F-key cap, light F-key bar, hover (1 text items)
PASS  worst  6.46:1  #151B42 on #4EABDD  arco-night on the outer wrapper | quiet F-key cap, states block, rest (4 text items)
PASS  worst  6.46:1  #151B42 on #4EABDD  arco-night on the outer wrapper | quiet F-key cap, states block, hover (4 text items)
PASS  worst  6.46:1  #151B42 on #4EABDD  arco-night on the outer wrapper | quiet F-key cap, night panel, rest (3 text items)
PASS  worst  6.46:1  #151B42 on #4EABDD  arco-night on the outer wrapper | quiet F-key cap, night panel, hover (3 text items)
PASS  worst 13.97:1  #FFFFFF on #1F2858  arco-night on the outer wrapper | hero title, rest (1 text items)
PASS  worst  6.87:1  #A9B6D3 on #1F2858  arco-night on the outer wrapper | hero copy, rest (3 text items)
PASS  worst  6.87:1  #A9B6D3 on #1F2858  arco-night on the outer wrapper | swatch captions, rest (56 text items)
PASS  worst  6.87:1  #A9B6D3 on #1F2858  arco-night on the outer wrapper | icon captions, rest (60 text items)
PASS  worst  6.87:1  #A9B6D3 on #1F2858  arco-night on the outer wrapper | map legend, rest (7 text items)
PASS  worst  8.14:1  #A9B6D3 on #151B42  arco-night on the outer wrapper | page header title/sub/meta, rest (6 text items)
PASS  worst  8.14:1  #A9B6D3 on #151B42  arco-night on the outer wrapper | night panel header, rest (6 text items)
PASS  worst  8.14:1  #A9B6D3 on #151B42  arco-night on the outer wrapper | arco-header--night on light screen, rest (6 text items)
PASS  worst  6.55:1  #151B42 on #51ACDE  arco-night on the outer wrapper | band (fixed light surface), rest (6 text items)
PASS  worst  7.09:1  #151B42 on #61B2E3  arco-night on the outer wrapper | band (fixed light surface), hover (2 text items)
PASS  worst  5.44:1  #FFFFFF on #C62D45  arco-night on the outer wrapper | danger button, rest (12 text items)
PASS  worst  7.06:1  #FFFFFF on #A82439  arco-night on the outer wrapper | danger button, hover (12 text items)
PASS   30.0px >= 24px  light page | page header | logo logo-arco-spedizioni.svg
PASS   24.0px >= 24px  light page | night panel header | logo logo-arco-spedizioni-footer.svg
PASS   24.0px >= 24px  light page | night panel header | logo logo-arco-spedizioni-footer.svg
PASS   24.0px >= 24px  light page | arco-header--night | logo logo-arco-spedizioni-footer.svg
PASS   24.0px >= 24px  arco-night on the outer wrapper | page header | logo logo-arco-spedizioni-footer.svg
PASS   24.0px >= 24px  arco-night on the outer wrapper | night panel header | logo logo-arco-spedizioni-footer.svg
PASS   24.0px >= 24px  arco-night on the outer wrapper | night panel header | logo logo-arco-spedizioni-footer.svg
PASS   24.0px >= 24px  arco-night on the outer wrapper | arco-header--night | logo logo-arco-spedizioni-footer.svg
```

**The check fails on the defects it exists to catch.** The same tool run on the previous
`preview.html` with `arco-night` on the outer wrapper failed 126 checks in that mode. Among
them:

```text
FAIL  worst  1.00:1  #FFFFFF on #FFFFFF  arco-night on the outer wrapper | hero title, rest (1 text items)
FAIL  worst  2.04:1  #A9B6D3 on #FFFFFF  arco-night on the outer wrapper | hero copy, rest (3 text items)
FAIL  worst  1.00:1  #FFFFFF on #FFFFFF  arco-night on the outer wrapper | swatch captions, rest (56 text items)
FAIL  worst  1.00:1  #FFFFFF on #FFFFFF  arco-night on the outer wrapper | icon captions, rest (60 text items)
FAIL  worst  2.04:1  #A9B6D3 on #FFFFFF  arco-night on the outer wrapper | map legend, rest (7 text items)
```

Run with the previous CSS put back temporarily (no quiet key-cap rule, key-cap alpha .12, the
old field focus rules and a 23 px night logo), the light page failed 23 checks, including:

```text
FAIL   4.49:1 (>= 4.5)  #151B42 on #398CC0  light page | hover | night panel | arco-btn > kbd.arco-key "F10"
FAIL   4.49:1 (>= 4.5)  #151B42 on #398CC0  light page | hover | Elenco e moduli | arco-btn > kbd.arco-key "F10"
FAIL   4.49:1 (>= 4.5)  #151B42 on #398CC0  light page | hover | states block | arco-btn > kbd.arco-key "F10"
FAIL   2.76:1 (>= 3)  #0776A5 on #1F2858  light page | focus ring | night panel | input.arco-input.arco-input--code "MZ-CT"
FAIL   2.76:1 (>= 3)  #0776A5 on #1F2858  light page | focus ring | night panel | input.arco-input ""
FAIL   1.54:1 (>= 3)  #3E466F on #1F2858  light page | focus ring | night panel | input.arco-input.arco-input--code "0412"
FAIL   2.22:1 (>= 3)  #C62D45 on #412D58  light page | focus ring | night panel | input.arco-input.arco-input--code "AB 999 ZZ"
FAIL   2.76:1 (>= 3)  #0776A5 on #1F2858  light page | focus ring | night panel | select.arco-select "ROSSI MARCO"
FAIL   2.76:1 (>= 3)  #0776A5 on #1F2858  light page | focus ring | night panel | textarea.arco-textarea "Scarico con sponda idraulica."
FAIL   1.26:1 (>= 3)  #D9E2EF on #F9FBFD  light page | focus ring | states block | input.arco-input.arco-input--code "0412"
FAIL   23.0px >= 24px  light page | night panel header | logo logo-arco-spedizioni-footer.svg
FAIL   23.0px >= 24px  light page | arco-header--night | logo logo-arco-spedizioni-footer.svg
FAIL  worst  3.96:1  #0776A5 on #E3E3E8  light page | quiet F-key cap, light F-key bar, rest (1 text items)
FAIL  worst  3.54:1  #0776A5 on #CED9E4  light page | quiet F-key cap, light F-key bar, hover (1 text items)
```

These match the reviewer's measurements (3.98:1 and 3.57:1 for the quiet cap). This tool reads
the worst pixel, which puts it a few hundredths lower. The run also turned up defects the
token check could not see:
* the primary key cap on hover was painted at 4.49:1, although the token maths says 4.54:1;
  the cap alpha is now .08, painted at 4.82:1;
* on night surfaces the field focus border used the fixed sky-ink (2.76:1); it now uses
  `text-link`, sky-ink on light screens and sky at night;
* on readonly fields the readonly border hid the focus border (1.26:1) in both modes;
* the invalid border was 2.22:1 at night; it now uses `danger-text`.

The next review raised five more cases. The previous `theme.css`, run through the
extended check against the current preview, fails each case the review raised:

```text
FAIL   3.27:1 (>= 4.5)  #0776A5 on #151B42  light page | rest | states block | arco-header__meta > button.arco-btn.arco-btn--quiet.arco-btn--sm "Aiuto"
FAIL   1.10:1 (>= 4.5)  #151B42 on #0E1330  light page | rest | night panel | arco-row > span.arco-badge "Chiuso"
FAIL  light page | disabled vs enabled | night panel | arco-btn arco-btn--ghost :disabled "F12Annulla": IDENTICAL to enabled (rgba(0, 0, 0, 0) / rgb(255, 255, 255) / rgba(255, 255, 255, 0.5))
FAIL   1.00:1 (>= 3)  no change on #F06E77  light page | focus ring | night panel | input.arco-input.arco-input--code "AB 999 ZZ"
FAIL   1.00:1 (>= 3)  no change on #FFFFFF  light page | focus ring | page | button. "EN"
FAIL   1.00:1 (>= 4.5)  #FFFFFF on no glyph pixels  arco-night on the outer wrapper | rest | Rete e semirimorchio | pv-map > text.arco-map__label (glyph on halo, 0 px, 5th percentile) "Monza"
```

The fixes:
* `arco-header--night` carries the night token set;
* `arco-band` restores the light tokens inside night, and its ghost buttons keep the light
  ghost look;
* map labels draw their halo in `--arco-surface-card`;
* the disabled button rule now comes last and outranks the variant, hover and night rules;
* fields get a 2 px `text-link` focus outline;
* the language switch draws its focus ring inside, because it clips its children.

That last one was found by the new focus check: the switch's `overflow: hidden` clipped the
ring, so focus changed nothing. With the fixes:

```text
PASS  16.57:1 (>= 4.5)  #151B42 on #FFFFFF  light page | rest | Rete e semirimorchio | pv-map > text.arco-map__label (glyph on halo, 167 px, 5th percentile) "Monza"
PASS  16.57:1 (>= 4.5)  #151B42 on #FFFFFF  light page | rest | Rete e semirimorchio | pv-map > text.arco-map__label (glyph on halo, 135 px, 5th percentile) "Roma"
PASS  16.57:1 (>= 4.5)  #151B42 on #FFFFFF  light page | rest | Rete e semirimorchio | pv-map > text.arco-map__label (glyph on halo, 189 px, 5th percentile) "Catania"
PASS  16.57:1 (>= 4.5)  #151B42 on #FFFFFF  light page | rest | Rete e semirimorchio | pv-map > text.arco-map__label (glyph on halo, 203 px, 5th percentile) "Cagliari"
PASS  13.97:1 (>= 4.5)  #FFFFFF on #1F2858  arco-night on the outer wrapper | rest | Rete e semirimorchio | pv-map > text.arco-map__label (glyph on halo, 168 px, 5th percentile) "Monza"
PASS  13.97:1 (>= 4.5)  #FFFFFF on #1F2858  arco-night on the outer wrapper | rest | Rete e semirimorchio | pv-map > text.arco-map__label (glyph on halo, 136 px, 5th percentile) "Roma"
PASS  13.97:1 (>= 4.5)  #FFFFFF on #1F2858  arco-night on the outer wrapper | rest | Rete e semirimorchio | pv-map > text.arco-map__label (glyph on halo, 193 px, 5th percentile) "Catania"
PASS  13.97:1 (>= 4.5)  #FFFFFF on #1F2858  arco-night on the outer wrapper | rest | Rete e semirimorchio | pv-map > text.arco-map__label (glyph on halo, 210 px, 5th percentile) "Cagliari"
PASS  worst 16.57:1  #151B42 on #FFFFFF  light page | map labels (glyph on halo), rest (4 text items)
PASS  worst  6.46:1  #151B42 on #4EABDD  light page | quiet action in arco-header--night, rest (4 text items)
PASS  worst  5.45:1  #4EABDD on #1F2858  light page | quiet action in arco-header--night, hover (4 text items)
PASS  worst  4.52:1  #077E61 on #E6F6F1  light page | components nested in the band, rest (20 text items)
PASS  worst  5.07:1  #FFFFFF on #0776A5  light page | components nested in the band, hover (8 text items)
PASS  worst 13.97:1  #FFFFFF on #1F2858  arco-night on the outer wrapper | map labels (glyph on halo), rest (4 text items)
PASS  worst  6.46:1  #151B42 on #4EABDD  arco-night on the outer wrapper | quiet action in arco-header--night, rest (4 text items)
PASS  worst  5.45:1  #4EABDD on #1F2858  arco-night on the outer wrapper | quiet action in arco-header--night, hover (4 text items)
PASS  worst  4.52:1  #077E61 on #E6F6F1  arco-night on the outer wrapper | components nested in the band, rest (20 text items)
PASS  worst  5.07:1  #FFFFFF on #0776A5  arco-night on the outer wrapper | components nested in the band, hover (8 text items)
```

**Background-painting components and their contents.** The last review found three cases in
a standalone `arco-header--night` on a light wrapper and in a night textarea. The previous
`theme.css`, run against the current preview, reproduces each of them, and the component
matrix turns up more of the same kind (54 failures on the light page):

```text
FAIL   1.19:1 (>= 4.5)  #151B42 on #1F2858  light page | hover | states block | arco-row > button.arco-btn.arco-btn--ghost.arco-btn--sm "Annulla"  [component states block / header--night]
FAIL   1.02:1 (>= 4.5)  #161C2D on #151B42  light page | rest | states block | arco-header > span "Hub Monza"  [component states block / header--night]
FAIL   3.95:1 (>= 4.5)  #757575 on #0E1330  light page | rest | night panel | arco-field > textarea.arco-textarea "placeholder: Istruzioni per lo scarico"
FAIL   2.12:1 (>= 3)  #4EABDD on #C62D45  light page | focus ring | night panel | textarea.arco-textarea "Nota"  [component night panel / msg--solid --danger]
FAIL  18/20 required checks  light page | coverage | night panel / msg: missing or failing textarea placeholder, rest, quiet rest
```

The first run of the matrix against the fixed header and placeholder rules still failed on
messages: a quiet button is sky-ink on the danger tint (4.27:1) and on the night tints (3.72 to
4.37:1), 1.07:1 on the solid danger bar, and every focus ring inside the solid danger bar was
the sky outline on red (1.07 / 2.12:1).

The fixes:
* `arco-header--night` sets `color: var(--arco-text-primary)`, which is white under its night
  tokens, and `arco-header` sets the same on the light header, so plain children inherit an ink
  that suits the surface;
* ghost buttons in `arco-header--night` take the night ghost look (transparent, white label,
  translucent white border), and a later rule restores the `surface-selected` hover that the
  night and band ghost resets would otherwise cancel;
* `.arco-textarea::placeholder` joins `.arco-input::placeholder` (`text-secondary`, opacity 1);
* every component that paints a background sets its own text colour: header, language switch,
  F-key bar, card, KPI, table wrap, each message tone, readonly field, the secondary and danger
  key caps, timeline and floor (the floor is a fixed white surface, so its ink is fixed navy);
* inside a message bar `--arco-text-link` is the message's own ink, and white on the solid danger
  bar, where the quiet button hovers to the darker danger fill.

With the fixes (the Genie-host and dark-scheme modes give the same numbers):

```text
PASS  worst 16.57:1  #FFFFFF on #151B42  light page | ghost button in arco-header--night, rest (8 text items)
PASS  worst 13.97:1  #FFFFFF on #1F2858  light page | ghost button in arco-header--night, hover (8 text items)
PASS  worst  6.46:1  #4EABDD on #151B42  light page | ghost button in arco-header--night, focus ring (4 focus rings, focused vs blurred, >= 3)
PASS  worst 16.57:1  #FFFFFF on #151B42  light page | ordinary text in arco-header--night, rest (4 text items)
PASS  worst  5.76:1  #506690 on #FFFFFF  light page | empty textarea placeholder, rest (28 text items)
PASS  worst  4.89:1  #0776A5 on #F9FBFD  light page | empty textarea placeholder, focus ring (28 focus rings, focused vs blurred, >= 3)
PASS  worst  5.44:1  #FFFFFF on #C62D45  light page | bare text child, every component, rest (26 text items)
PASS  worst  5.76:1  #506690 on #FFFFFF  light page | empty field placeholders, every component, rest (52 text items)
PASS  worst  5.07:1  #0776A5 on #FFFFFF  light page | empty field placeholders, every component, focus ring (52 focus rings, focused vs blurred, >= 3)
PASS  worst  5.07:1  #FFFFFF on #0776A5  light page | buttons inside every component, rest (260 text items)
PASS  worst  4.53:1  #0776A5 on #E8F4FB  light page | buttons inside every component, hover (260 text items)
PASS  worst  5.07:1  #0776A5 on #FFFFFF  light page | buttons inside every component, focus ring (130 focus rings, focused vs blurred, >= 3)
PASS  worst 16.57:1  #FFFFFF on #151B42  arco-night on the outer wrapper | ghost button in arco-header--night, rest (8 text items)
PASS  worst 13.97:1  #FFFFFF on #1F2858  arco-night on the outer wrapper | ghost button in arco-header--night, hover (8 text items)
PASS  worst  6.46:1  #4EABDD on #151B42  arco-night on the outer wrapper | ghost button in arco-header--night, focus ring (4 focus rings, focused vs blurred, >= 3)
PASS  worst 16.57:1  #FFFFFF on #151B42  arco-night on the outer wrapper | ordinary text in arco-header--night, rest (4 text items)
PASS  worst  8.94:1  #A9B6D3 on #0E1330  arco-night on the outer wrapper | empty textarea placeholder, rest (28 text items)
PASS  worst  5.44:1  #FFFFFF on #C62D45  arco-night on the outer wrapper | empty textarea placeholder, focus ring (28 focus rings, focused vs blurred, >= 3)
PASS  worst  5.44:1  #FFFFFF on #C62D45  arco-night on the outer wrapper | bare text child, every component, rest (26 text items)
PASS  worst  8.94:1  #A9B6D3 on #0E1330  arco-night on the outer wrapper | empty field placeholders, every component, rest (52 text items)
PASS  worst  5.44:1  #FFFFFF on #C62D45  arco-night on the outer wrapper | empty field placeholders, every component, focus ring (52 focus rings, focused vs blurred, >= 3)
PASS  worst  5.07:1  #FFFFFF on #0776A5  arco-night on the outer wrapper | buttons inside every component, rest (260 text items)
PASS  worst  4.82:1  #151B42 on #3B92C6  arco-night on the outer wrapper | buttons inside every component, hover (260 text items)
PASS  worst  5.44:1  #FFFFFF on #C62D45  arco-night on the outer wrapper | buttons inside every component, focus ring (130 focus rings, focused vs blurred, >= 3)
```

A coverage check that cannot fail would prove nothing, so the matrix was checked the other way
too. With one textarea and one ghost button removed from one component, the run fails that
component:

```text
FAIL  15/20 required checks  light page | coverage | night panel / card: missing or failing textarea placeholder, rest, ghost rest, ghost hover, ghost focus, textarea focus
```

## 2. Chart palettes: dataviz validator

`tools/validate-palettes.sh <path-to-dataviz>/scripts/validate_palette.js`. A required
palette passes only when the validator exits 0 *and* prints a complete report. A complete
report has:
* the `Palette (...): N slots` header, with N matching the number of colours passed in;
* a `[PASS]` or `[WARN]` line for every check of that palette kind (five for categorical,
  four for ordinal);
* the `ALL CHECKS PASS` verdict.

The script exits 1 unless all 8 required palettes did. This matters because the validator only
runs its command-line mode when its file is named `validate_palette.js`. A renamed copy prints
nothing and exits 0, and the old script reported that as a pass. A missing file exits 2.

Run with the validator path broken (a renamed copy), exit status 1:

```text
$ node validate_palette.js #2A8BC9,#E2611D,#A23B72,#2E8B2E,#7C69EF,#00A285,#BF8400,#DB5A93 --mode light --surface #FFFFFF
  !! required palette not validated: no 'Palette (...): 8 slots' header; no passing 'Lightness band' line; no passing 'Chroma floor' line; no passing 'CVD separation' line; no passing 'Normal-vision floor' line; no passing 'Contrast vs surface' line; no 'ALL CHECKS PASS' verdict;
RESULT: FAILED - 0 of 8 required palettes produced a complete passing report
```

Run with a path that doesn't exist, exit status 2:

```text
validator not found: /tmp/arco/vbroken/nonexistent.js
RESULT: FAILED - validator did not run
```

The previous script, given the same renamed copy, exited 0 and printed
`RESULT: all required palettes pass`.

Run correctly, exit status 0:

```text
RESULT: all required palettes pass (8 of 8 complete reports)
```

A negative test with a deliberately colliding slot also exits 1. This is the validator from the
Claude Code `dataviz` skill (OKLCH lightness band, chroma floor, CVD separation simulated with
Machado 2009 protan/deutan, normal-vision floor, contrast against the surface). It isn't
vendored here.

Reading the results:

* **Categorical 8 (lines and hubs):** passes every check on white and on Arco's page surface
  `#F9FBFD`, and the night steps pass on navy `#151B42`. Worst adjacent CVD ΔE is 10.9 light
  and 11.2 night (target ≥ 8). The slot order was chosen by enumerating every order with brand
  blue fixed first, keeping only orders that pass every gate in both modes *and* whose first
  three slots pass all-pairs, then taking the best minimum adjacent ΔE.
* On the sunken surface `#F1F4F8`, two slots dip to 2.9:1 (WARN). Draw charts on white cards,
  as the components do.
* **Map arcs:** maps are an any-pair form, so only slots 1-3 get line colours. They pass
  all-pairs in both modes (CVD ΔE 13.6 / 13.7). Other lines use `cat-other` grey.
* **Freight classes** (standard, ADR, HACCP, wine): pass all-pairs CVD (worst 11.5,
  HACCP↔ADR, protan). The first green tried for HACCP collapsed onto ADR orange (ΔE 1.6
  protan) and was replaced by the teal `#13967A`. Standard (sky) and ADR (orange) are below 3:1
  against white (WARN). The relief the validator requires is built into the components: every
  floor-plan position has a pictogram or pallet number, a 3 px gap and a legend, and badges
  always carry a text label.
* **Utilisation ramp:** steps 300-700 pass the ordinal checks. The full 100-700 ramp is for
  continuous magnitude, where the lightest step is allowed to recede toward the surface. Its
  light-end FAIL is the validator's documented expected result for a sequential ramp.

```text
## Categorical (lines / hubs), light surface - adjacent pairs

$ node validate_palette.js #2A8BC9,#E2611D,#A23B72,#2E8B2E,#7C69EF,#00A285,#BF8400,#DB5A93 --mode light --surface #FFFFFF

Palette (light, surface #FFFFFF, categorical): 8 slots
  [PASS] Lightness band         all 8 inside L 0.43–0.78
  [PASS] Chroma floor           all 8 >= 0.1
  [PASS] CVD separation         worst adjacent #2E8B2E↔#A23B72 ΔE 10.9 (deutan) · tritan 7.8
  [PASS] Normal-vision floor    worst adjacent #BF8400↔#00A285 ΔE 19.4 (normal)
  [PASS] Contrast vs surface    all 8 >= 3:1

  → ALL CHECKS PASS  (CVD in the 6–8 floor band is legal ONLY with secondary encoding: direct labels, gaps, or texture)
## Categorical, Arco page surface #F9FBFD

$ node validate_palette.js #2A8BC9,#E2611D,#A23B72,#2E8B2E,#7C69EF,#00A285,#BF8400,#DB5A93 --mode light --surface #F9FBFD

Palette (light, surface #F9FBFD, categorical): 8 slots
  [PASS] Lightness band         all 8 inside L 0.43–0.78
  [PASS] Chroma floor           all 8 >= 0.1
  [PASS] CVD separation         worst adjacent #2E8B2E↔#A23B72 ΔE 10.9 (deutan) · tritan 7.8
  [PASS] Normal-vision floor    worst adjacent #BF8400↔#00A285 ΔE 19.4 (normal)
  [PASS] Contrast vs surface    all 8 >= 3:1

  → ALL CHECKS PASS  (CVD in the 6–8 floor band is legal ONLY with secondary encoding: direct labels, gaps, or texture)
## Categorical, sunken surface #F1F4F8

$ node validate_palette.js #2A8BC9,#E2611D,#A23B72,#2E8B2E,#7C69EF,#00A285,#BF8400,#DB5A93 --mode light --surface #F1F4F8

Palette (light, surface #F1F4F8, categorical): 8 slots
  [PASS] Lightness band         all 8 inside L 0.43–0.78
  [PASS] Chroma floor           all 8 >= 0.1
  [PASS] CVD separation         worst adjacent #2E8B2E↔#A23B72 ΔE 10.9 (deutan) · tritan 7.8
  [PASS] Normal-vision floor    worst adjacent #BF8400↔#00A285 ΔE 19.4 (normal)
  [WARN] Contrast vs surface    below 3:1 — relief required (visible labels or table view): [["#00A285",2.93],["#BF8400",2.92]]

  → ALL CHECKS PASS  (CVD in the 6–8 floor band is legal ONLY with secondary encoding: direct labels, gaps, or texture)
## Categorical, night surface (navy board / night map)

$ node validate_palette.js #45A3D6,#EA7231,#C7487A,#3FAE3F,#9887EF,#14B593,#C9900A,#E46FA3 --mode dark --surface #151B42

Palette (dark, surface #151B42, categorical): 8 slots
  [PASS] Lightness band         all 8 inside L 0.48–0.7
  [PASS] Chroma floor           all 8 >= 0.1
  [PASS] CVD separation         worst adjacent #3FAE3F↔#C7487A ΔE 11.2 (deutan) · tritan 6.4
  [PASS] Normal-vision floor    worst adjacent #C7487A↔#EA7231 ΔE 16.3 (normal)
  [PASS] Contrast vs surface    all 8 >= 3:1

  → ALL CHECKS PASS  (CVD in the 6–8 floor band is legal ONLY with secondary encoding: direct labels, gaps, or texture)
## Map arcs: first three slots, all pairs (light)

$ node validate_palette.js #2A8BC9,#E2611D,#A23B72 --mode light --surface #FFFFFF --pairs all

Palette (light, surface #FFFFFF, categorical): 3 slots
  [PASS] Lightness band         all 3 inside L 0.43–0.78
  [PASS] Chroma floor           all 3 >= 0.1
  [PASS] CVD separation         worst all-pairs #A23B72↔#2A8BC9 ΔE 13.6 (deutan) · tritan 15.4
  [PASS] Normal-vision floor    worst all-pairs #A23B72↔#E2611D ΔE 19.9 (normal)
  [PASS] Contrast vs surface    all 3 >= 3:1

  → ALL CHECKS PASS  (CVD in the 6–8 floor band is legal ONLY with secondary encoding: direct labels, gaps, or texture)
## Map arcs: first three slots, all pairs (night)

$ node validate_palette.js #45A3D6,#EA7231,#C7487A --mode dark --surface #151B42 --pairs all

Palette (dark, surface #151B42, categorical): 3 slots
  [PASS] Lightness band         all 3 inside L 0.48–0.7
  [PASS] Chroma floor           all 3 >= 0.1
  [PASS] CVD separation         worst all-pairs #C7487A↔#45A3D6 ΔE 13.7 (deutan) · tritan 9.8
  [PASS] Normal-vision floor    worst all-pairs #C7487A↔#EA7231 ΔE 16.3 (normal)
  [PASS] Contrast vs surface    all 3 >= 3:1

  → ALL CHECKS PASS  (CVD in the 6–8 floor band is legal ONLY with secondary encoding: direct labels, gaps, or texture)
## Freight classes on the trailer floor plan (standard, ADR, HACCP, wine), all pairs

$ node validate_palette.js #4EABDD,#F08A1C,#13967A,#8E2346 --mode light --surface #FFFFFF --pairs all

Palette (light, surface #FFFFFF, categorical): 4 slots
  [PASS] Lightness band         all 4 inside L 0.43–0.78
  [PASS] Chroma floor           all 4 >= 0.1
  [PASS] CVD separation         worst all-pairs #13967A↔#F08A1C ΔE 11.5 (protan) · tritan 10.3
  [PASS] Normal-vision floor    worst all-pairs #13967A↔#4EABDD ΔE 15.7 (normal)
  [WARN] Contrast vs surface    below 3:1 — relief required (visible labels or table view): [["#4EABDD",2.56],["#F08A1C",2.51]]

  → ALL CHECKS PASS  (CVD in the 6–8 floor band is legal ONLY with secondary encoding: direct labels, gaps, or texture)
## Utilisation ramp, ordinal use (steps 300-700)

$ node validate_palette.js #72B8E9,#50A4DB,#2584BB,#006495,#014467 --ordinal

Palette (light, surface #ffffff, ordinal ramp): 5 slots
  [PASS] Lightness monotone     steps read light→dark
  [PASS] Adjacent ΔL            all gaps >= 0.06
  [PASS] Light-end contrast     #72B8E9 at 2.15:1 vs surface
  [PASS] Single hue             hue spread 1°

  → ALL CHECKS PASS  (ordinal: one hue, monotone L, visible step gaps, light end clears surface)
## Utilisation ramp, full sequential 100-700 (informational; light end recedes by design, ordinal light-end FAIL expected)

Palette (light, surface #ffffff, ordinal ramp): 7 slots
  [PASS] Lightness monotone     steps read light→dark
  [PASS] Adjacent ΔL            all gaps >= 0.06
  [FAIL] Light-end contrast     #D9EFFE at 1.18:1 vs surface — below 2:1 floor
  [PASS] Single hue             hue spread 3°

  → FAILED — fix the marked checks  (ordinal: one hue, monotone L, visible step gaps, light end clears surface)

RESULT: all required palettes pass (8 of 8 complete reports)
```

## 3. theme.css is fully scoped

`node tools/check-theme.js` parses the stylesheet, including rules inside `@media`. It
fails on any selector that doesn't start with `.arco-app`. It also fails on a universal `*`
or bare pseudo-class descendant (such as `.arco-app *` or `.arco-app :hover`), any
`html`/`body`/`:root` selector, `position: fixed`, or a `vh` unit. Box-sizing, focus and
reduced-motion rules therefore target the kit's own components (`[class*="arco-"]`) and form
controls, not every descendant:

```text
/workspace/ibmi-agentic/trklog/brand/theme.css: 225 style rules, 281 selectors checked
  PASS every selector starts with .arco-app; no universal (*) or bare-pseudo descendants; no html/body/:root, no position:fixed, no vh units; keyframes prefixed arco-
```

`tools/grep-scope.sh` gives the same answer with plain grep, over the file with its comments
removed:

```text
selector lines in theme.css:            270
  ...starting with .arco-app:           270
  ...NOT starting with .arco-app:
      (none)
universal selectors (*) or bare pseudo-class descendants (' :x'):
      (none)
html / body / :root / * selectors, position:fixed, vh units:
      (none)
```

Both tools were also run on deliberately broken copies (`body{}`, `.foo`, `*`,
`.arco-app *`, `.arco-app :hover`, `position:fixed`, `100vh`) and flagged every line.

`map/italy.svg` has no `<style>` element, because a `<style>` inside an inlined SVG applies
to the whole host document. Each shape carries an inline `style` that reads the kit's custom
properties, with fallbacks.

**Genie host test.** The preview was also rendered inside a mock host page whose stylesheet
has `* {margin:0; padding:0; box-sizing:content-box}`, `html,body {font: 11px Times; color:#f0f}`,
the Genie skin's `[id="5250"] div {z-index:10; white-space:nowrap; padding:1px}`,
`button {all:unset}` and `h1-h4 {font-size:9px; color:red}`. The kit looked the same, and no
element overflowed the 1440 px viewport (scrollWidth 1440). That test found one gap, now fixed:
the skin's `div` rule also hit the `.arco-app` wrapper itself (a div), so `nowrap` was
inherited everywhere. The guard now covers the wrapper too.

## 4. Map projection

`node tools/verify-map.js` (exits 1 if any city or any Arco site misses). It projects each test city, checks it lands inside the right ISTAT
region polygon (even-odd point-in-polygon on the SVG path data) and that the unprojection
round-trips. It also checks that all 119 Arco sites land inside a region:

```text
city       lat        lng        x       y       region found       expected   round-trip error
Monza      45.564221  9.292766    253.3   205.1  lombardia          lombardia  1.4e-14  PASS
Roma       41.932300  12.623700   509.5   592.0  lazio              lazio      0.0e+0  PASS
Catania    37.437200  15.037500   695.2  1041.6  sicilia            sicilia    1.4e-14  PASS
Cagliari   39.241700  8.992800    230.2   864.6  sardegna           sardegna   7.1e-15  PASS
Arco sites inside exactly one region: 119/119
ALL PASS
```

Rendered plot: `map/verify.png`.

## 5. Reduced motion and colour scheme

Headless Chromium, `preview.html`, with `reducedMotion` set to `no-preference` and then to
`reduce`. `prefers-color-scheme` is left at its default. The figures are computed styles and
`document.getAnimations()` read from the live page:

```text
no-preference {"scheme":"light","durBase":"200ms","durArc":"1600ms","running":5,"names":"arco-dash,arco-pulse,arco-pop","arcAnimation":"arco-dash","buttonTransition":"0.15s, 0.15s, 0.15s","pulseDisplay":"inline","fontLoaded":true}
reduce        {"scheme":"light","durBase":"0ms","durArc":"0ms","running":0,"names":"","arcAnimation":"none","buttonTransition":"0s","pulseDisplay":"none","fontLoaded":true}
```

Under `reduce` every `--arco-dur-*` token becomes 0 ms, no animation runs, transitions are 0 s
and the hub pulse is hidden. The colour scheme stays light in both runs, because the kit is
light by design and only switches surface where you add `.arco-night`.

## 6. Self-hosting

Every render above was made with all `http(s)` requests blocked (`tools/render.js` aborts them
and logs them). Every run reported "no console errors, no external requests", and
`document.fonts.check('600 16px "Arco Hanken Grotesk"')` is `true`. Fonts, icons, logo and map
all load from the kit folder.
