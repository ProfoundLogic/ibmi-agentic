# Fonts: Hanken Grotesk

arcospedizioni.it sets everything in **HK Grotesk Pro** (`font-family:'HK Grotesk Pro'` in
`child-theme.min.css`, self-hosted HKGroteskPro-*.woff2). HK Grotesk Pro is a commercial
typeface and can't be redistributed. **Hanken Grotesk** is the open release of the same
design by the same designer (Alfredo Marco Pradil, Hanken Design Co.) under the SIL Open Font
License 1.1, so it is the substitute used here.

| File | Weight | Use |
|---|---|---|
| `HankenGrotesk-Light.woff2` | 300 | display and h1 (Arco sets large headings light) |
| `HankenGrotesk-Regular.woff2` | 400 | body, h2/h3 |
| `HankenGrotesk-Medium.woff2` | 500 | spare (emphasis in dense tables) |
| `HankenGrotesk-SemiBold.woff2` | 600 | buttons, labels, badges, card titles |
| `HankenGrotesk-Bold.woff2` | 700 | KPI values, key caps |
| `HankenGrotesk-Variable.woff2` | 100-900 | optional single-file alternative (for canvas or SVG text at odd weights) |

* **Source:** `https://github.com/google/fonts/tree/main/ofl/hankengrotesk`
  (`HankenGrotesk[wght].ttf`, v3.013, retrieved 2026-12-07). Upstream project:
  `https://github.com/marcologous/hanken-grotesk`.
* **Processing:** the static weights were instanced from the variable font with
  `fontTools.varLib.instancer`. Every file was then subset to Basic Latin, Latin-1, Latin
  Extended-A, general punctuation, €, arrows, × and − (Italian, English and most European
  place names) and saved as WOFF2. OpenType layout features were kept. The script is
  `tools/build-fonts.py`.
* **Figures:** Hanken Grotesk's default digits are already tabular (all 560 units), so numbers
  line up in tables and on the departure board without the `tnum` feature.
* **Licence:** `OFL.txt` (SIL Open Font License 1.1, Copyright 2021 The Hanken Grotesk Project
  Authors). The font declares no Reserved Font Name. Keep `OFL.txt` next to the font files when
  you copy them.
* **No CDN:** `theme.css` loads these files with relative `url('fonts/…')` paths, under the
  private family name `'Arco Hanken Grotesk'` so it can't collide with a host-page font.
  Nothing is fetched from Google Fonts or any other server.
