# Arco Spedizioni logo

Both files are Arco Spedizioni's own logo SVGs, downloaded byte for byte and **not modified**.
The logo is a trademark of Arco Spedizioni S.p.A. It is here only for this demo for Arco.
Don't redraw it, recolour it or use it for anything else.

| File | Source (Wayback snapshot of arcospedizioni.it, 2025-12-31) | Colours | Use on |
|---|---|---|---|
| `logo-arco-spedizioni.svg` (194.461 × 44.119) | `https://web.archive.org/web/2025id_/https://www.arcospedizioni.it/wp-content/themes/arcotheme-child/assets/logo-arco-spedizioni.svg` | swoosh `#4eabdd`, wordmark `#151c42` | white or very light backgrounds (`#FFFFFF`, `#F9FBFD`, `#F1F4F8`): the header bar, cards, print |
| `logo-arco-spedizioni-footer.svg` (150.695 × 34.192) | `https://web.archive.org/web/2025id_/https://www.arcospedizioni.it/wp-content/themes/arcotheme-child/assets/logo-arco-spedizioni-footer.svg` | all white `#fff` | navy `#151B42` (departure board, night header), sky `#4EABDD` (the site footer), dark photography |

The live paths are the same without the Wayback prefix
(`https://www.arcospedizioni.it/wp-content/themes/arcotheme-child/assets/…`).
The live site blocks scripted clients, so the files came from the archive.

SHA-256 (identical to the downloaded originals):

```
becd1fe57a77c156e3edcbaf4972e195b8352ef949562067188751cd2dbaefc5  logo-arco-spedizioni.svg
53448bbaf48d556f2df6f1cc091df406c5f6a963622ae2be54315932a5d15d67  logo-arco-spedizioni-footer.svg
```

## Usage rules

These rules are derived from how arcospedizioni.it uses the logo. Arco has no public brand
manual.

* **Background.** Use the colour logo only on white or near-white. Use the white logo only on
  navy, sky or a dark image. Never put the colour logo on sky or navy: the swoosh disappears
  on sky and the wordmark disappears on navy.
* **Minimum size.** 24 px high on screen (about 106 px wide), so that "SPEDIZIONI" stays
  legible. In print, 25 mm wide. In the 56 px web header bar use it at 28-32 px high
  (`.arco-header__logo` is 30 px). The white footer logo in a night header
  (`.arco-header__logo--night`) is 24 px, the minimum, so it never renders smaller than that.
* **Clear space.** Keep at least the height of the "SPEDIZIONI" line (about ⅓ of the logo's
  height) free on every side. At 30 px high that is 10 px. The preview shows the zone as a
  dashed box.
* **Proportions.** Scale by height only (`height: …; width: auto`). Never stretch, rotate,
  outline, add a shadow or set the wordmark in another typeface.
* **Tagline.** "Everywhere with care" is set separately in the UI typeface, never locked into
  the logo artwork.
* **Inline use.** The SVGs use generic class names (`.a`, `.b`) in an internal `<style>`. Use them
  with `<img src="…">` (as `theme.css` and the preview do). Don't paste the markup inline into a
  page, or those classes leak into the host page's CSS.
