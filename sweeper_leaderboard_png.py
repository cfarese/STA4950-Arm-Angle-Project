"""538-style sweeper arm angle tables: CSV from sweeper_leaderboard.R -> SVG -> PNG (headless Chrome).

Slide 1: the top 5 recommendations from 2024. Slide 2: what actually happened in 2025.
"""
import base64
import csv
import subprocess
import tempfile
from pathlib import Path

CSV = Path("plots/sweeper_arm_angle_leaderboard.csv")
CHROME = "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"

BG, INK, RULE, GREEN, RED = "#F0F0F0", "#222222", "#C8C8C8", "#2C6B4F", "#B23A2E"

LOGOS = Path("plots/team_logos")  # ESPN 500px PNGs, downloaded once
ESPN = {"108": "laa", "109": "ari", "110": "bal", "111": "bos", "112": "chc", "113": "cin", "114": "cle", "115": "col",
        "116": "det", "117": "hou", "118": "kc", "119": "lad", "120": "wsh", "121": "nym", "133": "oak", "134": "pit",
        "135": "sd", "136": "sea", "137": "sf", "138": "stl", "139": "tb", "140": "tex", "141": "tor", "142": "min",
        "143": "phi", "144": "atl", "145": "chw", "146": "mia", "147": "nyy", "158": "mil"}  # MLB team id -> ESPN abbr


def logo(team_id):
    path = LOGOS / f"{ESPN[team_id]}.png"
    if not path.exists():
        LOGOS.mkdir(exist_ok=True)
        subprocess.run(["curl", "-sfL", "-o", str(path),
                        f"https://a.espncdn.com/i/teamlogos/mlb/500/{path.name}"], check=True)
    return "data:image/png;base64," + base64.b64encode(path.read_bytes()).decode()


def name(p):
    last, first = [s.strip() for s in p.split(",", 1)]
    return f"{first} {last}"


def signed(x, unit=""):
    return f"{x:+.1f}{unit}".replace("-", "−")


def plain(text):
    return text, INK, False


def good_bad(x):  # bold green when Stuff+ goes up, red when it goes down
    return signed(x), GREEN if x >= 0 else RED, True


def render(rows, cols, stem, W=840, ROW_H=56, TOP=44):
    """cols: list of (header, center x, function(row) -> (text, color, bold))."""
    H = TOP + ROW_H * len(rows) + 8
    out = [f'<svg xmlns="http://www.w3.org/2000/svg" width="{W}" height="{H}" viewBox="0 0 {W} {H}" '
           f'font-family="Helvetica Neue, Helvetica, Arial, sans-serif">',
           f'<rect width="{W}" height="{H}" fill="{BG}"/>',
           f'<text x="28" y="31" font-size="15" font-weight="700" fill="{INK}">Pitcher</text>']
    out += [f'<text x="{cx}" y="31" font-size="15" font-weight="700" fill="{INK}" text-anchor="middle">{h}</text>'
            for h, cx, _ in cols]
    out.append(f'<rect x="12" y="{TOP - 1}" width="{W - 24}" height="1" fill="{RULE}"/>')
    for i, r in enumerate(rows):
        y0 = TOP + i * ROW_H
        out += [f'<text x="28" y="{y0 + 34}" font-size="19" font-weight="700" fill="{INK}">{i + 1}.</text>',
                f'<image x="54" y="{y0 + 10}" width="36" height="36" href="{logo(r["team_2024"])}"/>',
                f'<text x="100" y="{y0 + 34}" font-size="19" font-weight="700" fill="{INK}">{name(r["pitcher"])}</text>']
        for _, cx, cell in cols:
            text, color, bold = cell(r)
            weight = ' font-weight="700"' if bold else ""
            out.append(f'<text x="{cx}" y="{y0 + 35}" font-size="20"{weight} fill="{color}" text-anchor="middle">{text}</text>')
        out.append(f'<rect x="12" y="{y0 + ROW_H - 1}" width="{W - 24}" height="1" fill="{RULE}"/>')
    out.append("</svg>")

    svg, png = Path(f"plots/{stem}.svg"), Path(f"plots/{stem}.png")
    svg.write_text("\n".join(out))
    with tempfile.TemporaryDirectory() as tmp:
        html = Path(tmp, "page.html")
        html.write_text(f'<html><body style="margin:0">{svg.read_text()}</body></html>')
        subprocess.run([CHROME, "--headless", "--disable-gpu", "--hide-scrollbars", "--force-device-scale-factor=2",
                        f"--window-size={W},{H}", f"--screenshot={png.resolve()}", html.as_uri()],
                       check=True, capture_output=True)
    print(f"wrote {svg} and {png}")


rows = list(csv.DictReader(CSV.open()))[:5]


def num(col):
    return lambda r: float(r[col])


render(rows, [
    ("Current arm angle", 380, lambda r: plain(f"{num('arm_2024')(r):.1f}°")),
    ("Recommended change", 560, lambda r: plain(signed(num("shift")(r), "°"))),
    ("Expected Stuff+ gain", 740, lambda r: (signed(num("gain")(r)), GREEN, True)),
], "sweeper_arm_angle_leaderboard")

render(rows, [  # 2025: predicted change is the model at his actual 2025 angle vs. his 2024 angle
    ("Actual arm angle change", 390, lambda r: plain(signed(num("moved")(r), "°"))),
    ("Predicted Stuff+ change", 595, lambda r: plain(signed(num("pred_change")(r)))),
    ("Actual Stuff+ change", 790, lambda r: good_bad(num("stuff_change")(r))),
], "sweeper_arm_angle_actual", W=890)
