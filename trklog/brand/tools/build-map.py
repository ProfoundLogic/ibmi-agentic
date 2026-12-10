#!/usr/bin/env python3
"""Build map/italy.svg and map/projection.json from open boundary data.

Inputs (download once, pass the paths as arguments):
  1. ISTAT regional limits (CC BY 4.0) as redistributed by openpolis/geojson-italy:
     https://raw.githubusercontent.com/openpolis/geojson-italy/master/geojson/limits_IT_regions.geojson
  2. Natural Earth 1:10m Admin 0 countries (public domain):
     https://raw.githubusercontent.com/nvkelso/natural-earth-vector/master/geojson/ne_10m_admin_0_countries.geojson

Usage:
  python3 -I tools/build-map.py limits_IT_regions.geojson ne_10m_admin_0_countries.geojson map/

Projection: spherical Mercator, cropped to the bounds below and scaled so the
viewBox is 1000 units wide.  map/projection.js implements the same maths for
the browser; keep the constants in step (they are written to projection.json).
Standard library only.
"""
import json
import math
import sys

LNG_MIN, LNG_MAX = 6.0, 19.0
LAT_MIN, LAT_MAX = 35.2, 47.4
WIDTH = 1000.0

NEIGHBOURS = ["FRA", "CHE", "AUT", "SVN", "HRV", "BIH", "MNE", "ALB", "TUN", "DZA",
              "MLT", "DEU", "LIE", "MCO", "SMR", "VAT", "GRC"]

REGION_SLUG = {
    "01": "piemonte", "02": "valle-d-aosta", "03": "lombardia", "04": "trentino-alto-adige",
    "05": "veneto", "06": "friuli-venezia-giulia", "07": "liguria", "08": "emilia-romagna",
    "09": "toscana", "10": "umbria", "11": "marche", "12": "lazio", "13": "abruzzo",
    "14": "molise", "15": "campania", "16": "puglia", "17": "basilicata", "18": "calabria",
    "19": "sicilia", "20": "sardegna",
}
# Macro-areas as Arco uses them in its transit-time tables (Nord / Centro / Sud / Isole)
AREA = {"01": "nord", "02": "nord", "03": "nord", "04": "nord", "05": "nord", "06": "nord",
        "07": "nord", "08": "nord", "09": "centro", "10": "centro", "11": "centro",
        "12": "centro", "13": "sud", "14": "sud", "15": "sud", "16": "sud", "17": "sud",
        "18": "sud", "19": "isole", "20": "isole"}


STYLE_SEA = "fill:var(--arco-map-sea,#EAF4FB)"
STYLE_LAND = "fill:var(--arco-map-land-other,#F1F4F8);stroke:var(--arco-map-border-other,#D9E2EF);stroke-width:.8"
STYLE_REGION = ("fill:var(--arco-map-land,#FFFFFF);stroke:var(--arco-map-border,#ABBCD5);"
                "stroke-width:.7;stroke-linejoin:round")


def merc_y(lat):
    return math.log(math.tan(math.pi / 4 + math.radians(lat) / 2))


SCALE = WIDTH / math.radians(LNG_MAX - LNG_MIN)          # units per radian
Y_TOP = merc_y(LAT_MAX)
HEIGHT = (Y_TOP - merc_y(LAT_MIN)) * SCALE


def project(lng, lat):
    return (math.radians(lng - LNG_MIN) * SCALE, (Y_TOP - merc_y(lat)) * SCALE)


def simplify(pts, tol):
    """Douglas-Peucker on a list of (x, y)."""
    if len(pts) > 1 and pts[0] == pts[-1]:
        pts = pts[:-1]          # closed ring: simplify it as an open polyline
    if len(pts) < 3:
        return pts
    keep = [False] * len(pts)
    keep[0] = keep[-1] = True
    stack = [(0, len(pts) - 1)]
    while stack:
        a, b = stack.pop()
        ax, ay = pts[a]
        bx, by = pts[b]
        dx, dy = bx - ax, by - ay
        norm = math.hypot(dx, dy) or 1e-12
        best, idx = -1.0, -1
        for i in range(a + 1, b):
            px, py = pts[i]
            d = abs(dy * px - dx * py + bx * ay - by * ax) / norm
            if d > best:
                best, idx = d, i
        if best > tol and idx > 0:
            keep[idx] = True
            stack.append((a, idx))
            stack.append((idx, b))
    return [p for p, k in zip(pts, keep) if k]


def clip_rect(pts, xmin, ymin, xmax, ymax):
    """Sutherland-Hodgman clip of a closed ring against a rectangle."""
    def clip(points, inside, inter):
        out = []
        if not points:
            return out
        prev = points[-1]
        for cur in points:
            if inside(cur):
                if not inside(prev):
                    out.append(inter(prev, cur))
                out.append(cur)
            elif inside(prev):
                out.append(inter(prev, cur))
            prev = cur
        return out

    def ix(x0):
        return lambda p, q: (x0, p[1] + (q[1] - p[1]) * (x0 - p[0]) / ((q[0] - p[0]) or 1e-12))

    def iy(y0):
        return lambda p, q: (p[0] + (q[0] - p[0]) * (y0 - p[1]) / ((q[1] - p[1]) or 1e-12), y0)

    pts = clip(pts, lambda p: p[0] >= xmin, ix(xmin))
    pts = clip(pts, lambda p: p[0] <= xmax, ix(xmax))
    pts = clip(pts, lambda p: p[1] >= ymin, iy(ymin))
    pts = clip(pts, lambda p: p[1] <= ymax, iy(ymax))
    return pts


def rings_of(geom):
    if geom["type"] == "Polygon":
        return [r for r in geom["coordinates"]]
    if geom["type"] == "MultiPolygon":
        return [r for poly in geom["coordinates"] for r in poly]
    return []


def area(pts):
    return abs(sum(pts[i][0] * pts[i - 1][1] - pts[i - 1][0] * pts[i][1] for i in range(len(pts)))) / 2


def path_d(rings):
    parts = []
    for r in rings:
        parts.append("M" + "L".join(f"{x:.1f},{y:.1f}" for x, y in r) + "Z")
    return "".join(parts)


def build_rings(geom, tol, min_area, clip=False):
    out = []
    for ring in rings_of(geom):
        pts = [project(lng, lat) for lng, lat in ring]
        if clip:
            pts = clip_rect(pts, -20, -20, WIDTH + 20, HEIGHT + 20)
            if len(pts) < 3:
                continue
        pts = simplify(pts, tol)
        if len(pts) >= 4 and area(pts) >= min_area:
            # drop the duplicated closing point, Z closes the ring
            if pts[0] == pts[-1]:
                pts = pts[:-1]
            out.append(pts)
    return out


def main():
    regions_path, ne_path, out_dir = sys.argv[1], sys.argv[2], sys.argv[3].rstrip("/")
    regions = json.load(open(regions_path, encoding="utf-8"))
    ne = json.load(open(ne_path, encoding="utf-8"))

    lines = [
        f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {WIDTH:.0f} {HEIGHT:.1f}" '
        f'width="{WIDTH:.0f}" height="{HEIGHT:.1f}" role="img" aria-labelledby="arco-map-title" '
        f'data-projection="mercator" data-lng-min="{LNG_MIN}" data-lng-max="{LNG_MAX}" '
        f'data-lat-min="{LAT_MIN}" data-lat-max="{LAT_MAX}">',
        '<title id="arco-map-title">Italia - regioni (ISTAT, CC BY 4.0) e paesi confinanti (Natural Earth, pubblico dominio)</title>',
        '<!-- Boundaries: ISTAT regional limits 2026 via openpolis/geojson-italy (CC BY 4.0);'
        ' neighbouring countries: Natural Earth 1:10m (public domain). Built by tools/build-map.py.'
        ' Projection: see projection.json / projection.js. -->',
        # No <style> element: an inlined SVG's <style> applies to the whole host document.
        # Each element carries its own inline style, themable through CSS custom properties.

        f'<rect class="arco-map-sea" style="{STYLE_SEA}" x="0" y="0" width="{WIDTH:.0f}" height="{HEIGHT:.1f}"/>',
        '<g id="neighbours">',
    ]
    for f in ne["features"]:
        code = f["properties"]["ADM0_A3"]
        if code not in NEIGHBOURS:
            continue
        rings = build_rings(f["geometry"], tol=0.9, min_area=4, clip=True)
        if rings:
            lines.append(f'<path class="arco-map-land" style="{STYLE_LAND}" data-iso="{code}" d="{path_d(rings)}"/>')
    lines.append("</g>")
    lines.append('<g id="regions">')
    feats = sorted(regions["features"], key=lambda f: f["properties"]["reg_istat_code"])
    for f in feats:
        p = f["properties"]
        code = p["reg_istat_code"]
        rings = build_rings(f["geometry"], tol=0.4, min_area=0.8)
        name = p["reg_name"].replace("&", "&amp;").replace("'", "&#39;")
        lines.append(
            f'<path class="arco-map-region" style="{STYLE_REGION}" id="reg-{REGION_SLUG[code]}" data-istat="{code}" '
            f'data-iso="{p["reg_iso_3166_2"]}" data-area="{AREA[code]}" data-name="{name}" d="{path_d(rings)}"/>')
    lines.append("</g>")
    lines.append('<g id="overlay"></g>')
    lines.append("</svg>")
    with open(f"{out_dir}/italy.svg", "w", encoding="utf-8") as fh:
        fh.write("\n".join(lines) + "\n")

    proj = {
        "type": "mercator",
        "description": "Spherical Mercator (EPSG:3857 maths on a unit sphere), cropped and scaled to the italy.svg viewBox.",
        "viewBox": [0, 0, round(WIDTH), round(HEIGHT, 1)],
        "lngMin": LNG_MIN, "lngMax": LNG_MAX, "latMin": LAT_MIN, "latMax": LAT_MAX,
        "scale": SCALE,
        "yTop": Y_TOP,
        "formula": {
            "x": "(lng - lngMin) * PI/180 * scale",
            "y": "(yTop - ln(tan(PI/4 + lat*PI/360))) * scale",
        },
    }
    with open(f"{out_dir}/projection.json", "w", encoding="utf-8") as fh:
        json.dump(proj, fh, indent=2)
        fh.write("\n")
    print(f"viewBox 0 0 {WIDTH:.0f} {HEIGHT:.1f}; scale {SCALE:.4f}")


if __name__ == "__main__":
    main()
