"""Build the one-page district profiles.

Reads data/one_pager_data.csv (written by R/one_pager_data.R) and the maps in
template_one_pager/maps/ (written by R/one_pager_maps.R), fills
template_one_pager/template.html for each district and prints it to PDF with
headless Chrome.

Run from the school_profiles project root:

    python3 template_one_pager/build_one_pagers.py                 # every district
    python3 template_one_pager/build_one_pagers.py --only "Senate:25" "Common Council:1"
    python3 template_one_pager/build_one_pagers.py --milwaukee     # districts overlapping the city

Needs: jinja2, playwright (with Chrome or Chromium available).
All numbers come from the CSV; nothing is calculated here except shares and
rounding for display.
"""

import argparse
import base64
import csv
import math
from datetime import date
from pathlib import Path

from jinja2 import Environment, FileSystemLoader
from playwright.sync_api import sync_playwright

ROOT = Path(__file__).resolve().parent.parent
TPL_DIR = ROOT / "template_one_pager"
OUT_DIR = ROOT / "compiled_one_pagers"

# --- brand (CFC Brand Rules, updated 11/17/2026) -----------------------------
DARK_GREEN = "#395549"
SECTOR = {
    "district": {"label": "Traditional District Schools", "color": "#003349"},
    "charter": {"label": "Public Charter Schools", "color": "#6998ab"},
    "private": {"label": "Private Schools", "color": "#ed902d"},
}
# rating colors match the Fall 2026 report card data brief and the full profiles
RATINGS = [
    ("fails", "Fails to Meet", "#c0392b"),
    ("meets_few", "Meets Few", "#e8a598"),
    ("meets", "Meets", "#b8cfea"),
    ("exceeds", "Exceeds", "#7fa8d9"),
    ("sig_exceeds", "Significantly Exceeds", "#003349"),
    ("no_rating", "No Rating", "#bfbfbf"),
]
NOT_MEETING = "#c0392b"
MEETING = "#7fa8d9"
NO_RATING = "#bfbfbf"

# 2026-27 per-pupil funding (By the Numbers); gaps are calculated in R
PER_PUPIL = {"district": 18493, "charter": 12797, "private_k8": 11305, "private_hs": 13799}

# a district counts as reaching past the city when under 95% of its students
# are in Milwaukee schools
CROSSING_SHARE = 0.95

HOUSE_LABEL = {
    "Assembly": "Wisconsin State Assembly",
    "Senate": "Wisconsin State Senate",
    "Common Council": "Milwaukee Common Council",
    "MPS School Board": "MPS Board of School Directors",
    "City of Milwaukee": "Mayor of Milwaukee",
    "Milwaukee County": "Milwaukee County Executive",
}


def num(v):
    if v in ("", "NA", None):
        return None
    return float(v)


def comma(v):
    return f"{int(round(v)):,}"


def pct(v, digits=0):
    if v is None:
        return "n/a"
    return f"{v * 100:.{digits}f}%"


def money_short(v):
    """$27M / $8.3M / $650K, for the funding call-out."""
    if v >= 10e6:
        return f"${v / 1e6:.0f}M"
    if v >= 1e6:
        return f"${v / 1e6:.1f}M"
    return f"${v / 1e3:.0f}K"


def data_uri(path):
    mime = "image/svg+xml" if path.suffix == ".svg" else "image/png"
    return f"data:{mime};base64," + base64.b64encode(path.read_bytes()).decode()


def logo_path():
    """CFC wordmark: logo.svg if present, otherwise logo.png."""
    svg = TPL_DIR / "logo.svg"
    return svg if svg.exists() else TPL_DIR / "logo.png"


def donut_svg(parts, total, size=150, stroke=30):
    """parts: list of (value, color). Returns an SVG donut with the total in the middle."""
    r = (size - stroke) / 2
    c = 2 * math.pi * r
    out = [f'<svg viewBox="0 0 {size} {size}" width="{size}" height="{size}" role="img">']
    offset = 0.0
    for value, color in parts:
        if value <= 0:
            continue
        seg = c * value / total
        out.append(
            f'<circle cx="{size/2}" cy="{size/2}" r="{r}" fill="none" stroke="{color}" '
            f'stroke-width="{stroke}" stroke-dasharray="{seg:.3f} {c - seg:.3f}" '
            f'stroke-dashoffset="{-offset:.3f}" transform="rotate(-90 {size/2} {size/2})"/>'
        )
        offset += seg
    out.append(
        f'<text x="{size/2}" y="{size/2 - 1}" text-anchor="middle" font-size="21" '
        f'font-weight="700" fill="{DARK_GREEN}">{comma(total)}</text>'
        f'<text x="{size/2}" y="{size/2 + 14}" text-anchor="middle" font-size="9.5" '
        f'fill="{DARK_GREEN}">students</text></svg>'
    )
    return "".join(out)


def rating_svg(values, width=470, height=150):
    """values: list of (label, value, color). Vertical bars with value labels."""
    top, bottom = 18, 30
    plot_h = height - top - bottom
    vmax = max(v for _, v, _ in values) or 1
    slot = width / len(values)
    bar_w = slot * 0.62
    out = [f'<svg viewBox="0 0 {width} {height}" width="100%" role="img">']
    out.append(f'<line x1="0" y1="{top + plot_h}" x2="{width}" y2="{top + plot_h}" stroke="#c9c9c4" stroke-width="1"/>')
    for i, (label, v, color) in enumerate(values):
        h = plot_h * v / vmax
        x = i * slot + (slot - bar_w) / 2
        y = top + plot_h - h
        out.append(f'<rect x="{x:.1f}" y="{y:.1f}" width="{bar_w:.1f}" height="{h:.1f}" fill="{color}"/>')
        out.append(
            f'<text x="{x + bar_w/2:.1f}" y="{y - 4:.1f}" text-anchor="middle" font-size="10" '
            f'font-weight="700" fill="{DARK_GREEN}">{comma(v)}</text>'
        )
        words = label.split(" ")
        lines = [label] if len(label) <= 13 else [" ".join(words[:-1]), words[-1]]
        for j, line in enumerate(lines):
            out.append(
                f'<text x="{x + bar_w/2:.1f}" y="{top + plot_h + 12 + j * 10:.1f}" text-anchor="middle" '
                f'font-size="8.5" fill="{DARK_GREEN}">{line}</text>'
            )
    out.append("</svg>")
    return "".join(out)


def build_context(row):
    r = {k: v for k, v in row.items()}
    n = {k: num(v) for k, v in row.items() if k not in ("house", "title", "district", "name", "party_aff", "school_year")}
    house, district = r["house"], r["district"]
    total = n["total_students"]
    show_funding = n["show_funding"] == 1
    has_aoe = n["has_aoe"] == 1

    is_numbered = house in ("Assembly", "Senate", "Common Council", "MPS School Board")
    if is_numbered:
        title = f"District {district}" if district != "At-Large" else "At-Large"
    else:
        title = district

    sectors = []
    for key, meta in SECTOR.items():
        students = n[f"{key}_students"]
        rated = n[f"{key}_not_meeting"] + n[f"{key}_meeting"]
        s = {
            "key": key,
            "label": meta["label"],
            "color": meta["color"],
            "students": comma(students),
            "schools": int(n[f"{key}_schools"]),
            "share": pct(students / total) if total else "n/a",
            "empty": students == 0,
            "bar": [],
            "pct_not_meeting": pct(n[f"{key}_pct_not_meeting"]) if rated > 0 else None,
        }
        if students > 0:
            for field, color in (("not_meeting", NOT_MEETING), ("meeting", MEETING), ("no_rating", NO_RATING)):
                w = n[f"{key}_{field}"] / students * 100
                if w > 0:
                    s["bar"].append({"w": f"{w:.2f}", "color": color})
        sectors.append(s)

    # asterisk follows Academy of Excellence, a private school
    if has_aoe:
        sectors[2]["label"] += "*"

    # districts that reach past the city: per-pupil figures are Milwaukee's, so
    # they go in the Milwaukee call-out, not beside suburban schools' cards
    crossing = show_funding and n["mke_students"] < CROSSING_SHARE * total
    if show_funding and not crossing:
        sectors[0]["pp"] = f"${PER_PUPIL['district']:,}"
        sectors[0]["pp_note"] = "MPS"
        sectors[1]["pp"] = f"${PER_PUPIL['charter']:,}"
        sectors[1]["pp_gap"] = f"−${PER_PUPIL['district'] - PER_PUPIL['charter']:,}"
        sectors[2]["pp"] = f"${PER_PUPIL['private_k8']:,}"
        sectors[2]["pp_gap"] = f"−${PER_PUPIL['district'] - PER_PUPIL['private_k8']:,}"
        sectors[2]["pp_note"] = "K-8"
        sectors[2]["pp2"] = f"${PER_PUPIL['private_hs']:,}"
        sectors[2]["pp2_gap"] = f"−${PER_PUPIL['district'] - PER_PUPIL['private_hs']:,}"
        sectors[2]["pp2_note"] = "9-12"

    # who it serves: economic disadvantage and disability, plus the two largest race groups
    race = sorted(
        [("Black", n["pct_black"]), ("Hispanic", n["pct_hispanic"]), ("White", n["pct_white"]), ("Asian", n["pct_asian"])],
        key=lambda x: -(x[1] or 0),
    )
    tiles = [
        {"value": pct(race[0][1]), "label": race[0][0]},
        {"value": pct(n["pct_econ_disadv"]), "label": "Economically disadvantaged"},
        {"value": pct(race[1][1]), "label": race[1][0]},
        {"value": pct(n["pct_swd_public"]), "label": "Students with disabilities†"},
    ]
    also = " · ".join(
        [f"{lab} {pct(v)}" for lab, v in race[2:]] + [f"English learners {pct(n['pct_english_learners'])}"]
    )

    ratings = [(label, n[f"rating_{key}"], color) for key, label, color in RATINGS]

    map_path = TPL_DIR / "maps" / f"{house}__{district}.png"
    touches_mke = n["overlaps_milwaukee"] == 1

    return {
        "house_label": HOUSE_LABEL[house],
        "title": title,
        "official": r["name"],
        "logo": data_uri(logo_path()),
        "map": data_uri(map_path),
        "map_caption": "District in green · Milwaukee city limits in orange" if touches_mke else "District in green",
        "total": comma(total),
        "n_schools": int(n["n_schools"]),
        "donut": donut_svg([(n[f"{k}_students"], SECTOR[k]["color"]) for k in SECTOR], total),
        "sectors": sectors,
        "tiles": tiles,
        "also": also,
        "pct_not_meeting": pct(n["pct_not_meeting"]),
        "statewide_pct": pct(n["statewide_pct_not_meeting"]),
        "show_funding": show_funding,
        "crossing": crossing,
        "cards_have_funding": show_funding and not crossing,
        "pp": {k: f"${v:,}" for k, v in PER_PUPIL.items()},
        "funding_gap": money_short(n["funding_gap"]) if show_funding else None,
        "has_aoe": has_aoe,
        "aoe_students": comma(n["aoe_students"]) if has_aoe else None,
        "rating_chart": rating_svg(ratings),
        "school_year": r["school_year"],
        "updated": date.today().strftime("%B %Y"),
        "colors": {"dark_green": DARK_GREEN, "not_meeting": NOT_MEETING, "meeting": MEETING, "no_rating": NO_RATING},
    }


def out_path(row):
    house, district = row["house"], row["district"]
    if house in ("City of Milwaukee", "Milwaukee County"):
        name = f"{district} One-Pager.pdf"
    else:
        name = f"{house} District {district} One-Pager.pdf"
    return OUT_DIR / house / name


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--only", nargs="*", help='districts as "House:District", e.g. "Senate:25"')
    ap.add_argument("--milwaukee", action="store_true", help="only districts overlapping the City of Milwaukee")
    ap.add_argument("--html", action="store_true", help="also save the filled HTML next to each PDF")
    args = ap.parse_args()

    with open(ROOT / "data" / "one_pager_data.csv", newline="", encoding="utf-8") as f:
        rows = list(csv.DictReader(f))
    if args.only:
        wanted = set(args.only)
        rows = [r for r in rows if f"{r['house']}:{r['district']}" in wanted]
    if args.milwaukee:
        rows = [r for r in rows if r["overlaps_milwaukee"] == "1"]

    env = Environment(loader=FileSystemLoader(TPL_DIR), autoescape=False)
    tpl = env.get_template("template.html")

    with sync_playwright() as p:
        try:
            browser = p.chromium.launch(channel="chrome")
        except Exception:
            browser = p.chromium.launch()
        page = browser.new_page()
        for r in rows:
            html = tpl.render(**build_context(r))
            out = out_path(r)
            out.parent.mkdir(parents=True, exist_ok=True)
            if args.html:
                out.with_suffix(".html").write_text(html, encoding="utf-8")
            page.set_content(html, wait_until="load")
            page.pdf(path=str(out), format="Letter", print_background=True,
                     margin={"top": "0", "right": "0", "bottom": "0", "left": "0"})
            print("wrote", out.relative_to(ROOT))
        browser.close()


if __name__ == "__main__":
    main()
