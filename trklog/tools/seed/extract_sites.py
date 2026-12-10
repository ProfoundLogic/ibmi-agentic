#!/usr/bin/env python3
"""Extract Arco Spedizioni's branch network from its /filiali/ page.

    python3 -I extract_sites.py <saved-filiali.html> > sites.json

The live site (www.arcospedizioni.it) refuses scripted clients, so the page is
taken from the Internet Archive:

    curl -sL -o filiali.html \
      "https://web.archive.org/web/2025id_/https://www.arcospedizioni.it/filiali/"

The page embeds the network as a JavaScript literal, `var queryFiliali = [...]`.
This script parses that literal and writes a cleaned copy:

* HTML entities and typographic characters are reduced to plain Latin-1
  (curly apostrophe -> ', en dash -> -) so every name survives conversion to
  an EBCDIC CCSID 37 database field;
* repeated blanks are collapsed and leading/trailing blanks trimmed;
* lat/lng are numbers (the page mixes strings and numbers), rounded to 6 dp;
* the contact e-mail and phone fields are dropped (not needed by the demo);
* sites are sorted by name so the file is stable.
"""
import html
import json
import re
import sys

SOURCE = ("https://web.archive.org/web/2025id_/"
          "https://www.arcospedizioni.it/filiali/")

TRANSLATE = {
    "–": "-", "—": "-", "’": "'", "‘": "'",
    "“": '"', "”": '"', " ": " ",
}


def clean(text):
    text = html.unescape(text or "")
    for bad, good in TRANSLATE.items():
        text = text.replace(bad, good)
    text = re.sub(r"\s+", " ", text).strip()
    text.encode("latin-1")          # fail loudly on anything not Latin-1
    return text


def main(path):
    page = open(path, encoding="utf-8").read()
    match = re.search(r"var queryFiliali\s*=\s*(\[.*?\]);", page)
    if not match:
        raise SystemExit("var queryFiliali not found in %s" % path)
    raw = json.loads(match.group(1))
    sites = []
    for item in raw:
        sites.append({
            "name": clean(item["name"]),
            "address": clean(item["indirizzo"]),
            "lat": round(float(item["lat"]), 6),
            "lng": round(float(item["lng"]), 6),
            "type": clean(item["tipologia"]),
            "tier": clean(item.get("livello_filiale") or ""),
        })
    sites.sort(key=lambda s: s["name"])
    doc = {
        "source": SOURCE,
        "snapshot": "Internet Archive capture of 2025-12-31",
        "note": ("Arco Spedizioni S.p.A. branch network as published on its "
                 "/filiali/ page (var queryFiliali). Cleaned by "
                 "extract_sites.py; contact fields dropped."),
        "count": len(sites),
        "sites": sites,
    }
    json.dump(doc, sys.stdout, indent=1, ensure_ascii=False, sort_keys=False)
    sys.stdout.write("\n")


if __name__ == "__main__":
    main(sys.argv[1])
