"""How NEIS thinks (US batteries), step 1: body.html + source files -> index.html.

Every chart value is read from its source file here. The prose lives in body.html and is
checked against the same files by check_facts.py. Usage: python build.py
"""
import csv, html, json, pathlib, re

ROOT = pathlib.Path(__file__).resolve().parents[2]
NOTE = ROOT / "docs" / "how_neis_thinks_batteries"
STYLE = ROOT / "docs" / "integration" / "us_battery_assessment" / "index.html"  # NEIS house style and logo
POSTURE = ROOT / "dashboard" / "public" / "data" / "posture"
CHAIN = ROOT / "outputs" / "portfolio" / "pilot_us" / "battery_chain"
ASSESS = ROOT / "outputs" / "neis_integration" / "usa_batteries" / "assessment"
STAGES = ["Extraction", "Refining", "Components", "Assembly", "Deployment", "Recovery"]
PLAIN = dict(zip(STAGES, ["Mining", "Refining", "Pack parts", "Cells and packs", "Use on the grid", "Recycling"]))


def rows(path):
    with open(path, encoding="utf-8") as f:
        return list(csv.DictReader(f))


def cells():
    """US battery cells of the AIB Explorer posture bundle, by stage."""
    f = sorted(POSTURE.glob("posture-detail-USA.*.json"))
    assert len(f) == 1, f
    d = json.loads(f[0].read_text(encoding="utf-8"))
    return {c["stage"]: c for c in d["cells"] if c["tech"] == "Batteries"}


def value_parts(cell, attr):
    """Market, know-how and option readings, and the value they imply (docs/strategic_position.md)."""
    pts = {"yes": 1.0, "partly": 0.5, "no": 0.0}
    commons = sum(pts[attr[k]] for k in ("process_knowledge", "workforce_suppliers", "adjacent_innovation")) / 3
    leap = [pts[attr[k]] for k in ("beyond_novelty", "cost_perf_advantage", "incumbent_vulnerable", "scale_pathway")] if attr["leap_candidate"] == "yes" else [0.0]
    market, option = cell["prize"]["market"], sum(leap) / len(leap)
    mean = (market + commons + option) / 3
    raw = 0.6 * mean / 0.3658 if mean <= 0.3658 else 0.6 + 0.4 * (mean - 0.3658) / (1 - 0.3658)
    value = raw if max(commons, option) >= 0.5 else min(raw, 0.59)
    assert abs(value - cell["prize"]["value"]) < 0.006, (cell["stage"], value, cell["prize"]["value"])
    return market, commons, option, value, raw


def attributes():
    return {r["stage"]: r for r in rows(ROOT / "data" / "reference" / "posture_node_attributes.csv") if r["tech"] == "Batteries" and r["layer_id"] == "stage"}


def ips():
    out = {}
    for r in rows(NOTE / "ips_0.10.0_batteries.csv"):
        s = out.setdefault(r["stage"], {**{k: float(r[k]) for k in ("strength", "strength_lower", "strength_upper", "intensity")}, "n": int(r["n_policies"]), "barriers": {}})
        s["barriers"][r["barrier"]] = float(r["coverage"])
        if r["gateway"] == "True":
            s["gate"] = float(r["coverage"])
    return out


def ladder():
    """Cells kept in a cutoff -> least federal cost, $bn."""
    kept = next(r for r in rows(ASSESS / "objectives.csv") if (r["case"], r["portfolio"]) == ("central", "no_new_money"))
    out = {round(float(kept["security_cells_kept"]) * 100): 0.0}
    for r in rows(ROOT / "docs" / "portfolio" / "pam_battery_memo" / "data" / "path.csv"):
        m = re.fullmatch(r"floor:0\.(\d)", r["target"])
        if r["strategy"] == "all" and m and r["status"] == "optimal":
            out[int(m[1]) * 10] = float(r["fiscal_pv"]) / 1000
    for r in rows(ASSESS / "objectives.csv"):
        if r["case"] == "central" and r["portfolio"] in ("half_cover", "high_cover"):
            out[round(float(r["security_cells_kept"]) * 100)] = float(r["fiscal_pv"]) / 1000
    return dict(sorted(out.items()))


def regimes():
    return {r["regime"]: r for r in rows(CHAIN / "trade_choice.csv") if r["scenario"] == "CELLS80_2035"}


# ---- figures -------------------------------------------------------------------------------

def yard_svg(width, height, gate, cls, title):
    """One yard seen from the front: width = how much is inside, height = the fence, gap = the gate."""
    base, mid, step = 150, 170, 13
    x0, x1, g0, g1 = mid - width / 2, mid + width / 2, mid - gate / 2, mid + gate / 2
    posts = []
    for a, b in ((x0, g0), (g1, x1)):
        n = max(1, round((b - a) / step))
        w = (b - a) / n
        posts += [f'<rect x="{a:.1f}" y="{base - height * r:.1f}" width="{b - a:.1f}" height="4"/>' for r in (0.76, 0.34)]  # rails
        posts += [f'<path d="M{a + i * w + 2:.1f} {base}V{base - height + 6}l{w / 2 - 2:.1f} -6l{w / 2 - 2:.1f} 6V{base}z"/>' for i in range(n)]  # pickets
    return (f'<svg viewBox="0 0 340 166" role="img" aria-label="{title}"><g class="{cls}">{"".join(posts)}</g>'
            f'<line x1="6" x2="334" y1="{base + 1}" y2="{base + 1}" class="ground"/>'
            f'<path d="M{g0:.0f} {base + 7}h{gate:.0f}" class="gate"/></svg>')


def fig_yards():
    data = [
        ("Small yard", "y-small", 104, 128, 16, "High fence, narrow gate", "Someone could cut us off or switch us off",
         "Gateway and cloud software, battery firmware, anode graphite, lithium chemicals"),
        ("Medium yard", "y-mid", 210, 70, 60, "Medium fence, open gate", "We could lose, or never gain, a skill that matters",
         "Cells, cathode, pack parts, recycling, mining, grid storage"),
        ("Large yard", "y-large", 326, 22, 150, "Low fence, wide-open gate", "We could pay too much and build too slowly",
         "The steel box, on its own features. From other sectors: solar racking, ordinary grid cables"),
    ]
    h = "".join(f'<div class="yardcol"><h3>{t}</h3>{yard_svg(w, ht, g, c, f"{t}: {f.lower()}")}<p class="yf">{f}</p><p><b>The worry:</b> {worry}.</p><p><b>Inside:</b> {inside}.</p></div>'
                for t, c, w, ht, g, f, worry, inside in data)
    return ('<figure><p class="fig-t">The more dangerous the dependence, the smaller the yard and the higher the fence</p>'
            '<p class="fig-s">Width shows how much belongs inside. Height shows how hard we protect it. The gap is the gate: how freely trusted goods, firms and know-how come through.</p>'
            f'<div class="yards">{h}</div><figcaption>A drawing of the idea, not to scale.</figcaption></figure>')


def fig_tree():
    chip = lambda cls, t: f'<span class="chip"><i class="{cls}"></i>{t}</span>'
    q = [
        ("Could someone hurt us through it?", "A supplier who could cut us off, or a vendor who could reach in and switch things off.",
         f'<p>Yes: {chip("y-small", "Secure")}</p><p>No: go on to question 2.</p>'),
        ("Is it valuable beyond the sale?", "Does making it build skills, suppliers or a path to the next technology?",
         '<p>Either way, take the answer to question 3.</p>'),
        ("Is there a capability here to preserve, or build?", "Are we among the best at making it? If not, do we have a real foothold?",
         f'<p>Valuable, and we are among the best: {chip("y-mid", "Preserve")}</p><p>Valuable, and we have a foothold: {chip("y-mid", "Catch Up")}</p>'
         f'<p>Valuable or badly needed, but neither: {chip("y-mid", "Partner")}</p><p>None of these, or a plain commodity: {chip("y-large", "Watch")}</p>'),
        ("How high should the fence be?", "What do we keep out, what do we let in, and what do we build?",
         '<p>The lowest fence that does the job, a gate, and a plan to build.</p>'),
        ("Which policy, how much, and on what terms?", "What is actually stopping progress, and what would shift it?",
         '<p>A tool matched to the barrier, a size, conditions and an end.</p>'),
    ]
    h = "".join(f'<li><div><b>{a}</b><span>{b}</span></div><div class="ans">{c}</div></li>' for a, b, c in q)
    return ('<figure><p class="fig-t">Three questions sort the part. Two design the response</p>'
            f'<p class="fig-s">{chip("y-small", "Small yard")} {chip("y-mid", "Medium yard")} {chip("y-large", "Large yard")}</p>'
            f'<ol class="tree">{h}</ol><figcaption>Two details. Mature goods that show at least five of eight signs of being a commodity go to Watch, unless we are already among the best at making them. '
            'And equipment in use, such as storage on the grid or electric cars on the road, takes a side path: it gets a high, medium or low <b>deployment priority</b>, based on how much the energy system needs it.</figcaption></figure>')


def mini(v, cls):
    n = round(v * 100)
    return f'<span class="mini"><i class="{cls}" style="width:{max(n, 1)}%"></i></span><span class="mv">{n}</span>'


def fig_value(cell, attr):
    h = ""
    for s in ("Assembly", "Refining", "Recovery", "Components", "Extraction"):
        m, c, o, v, _ = value_parts(cell[s], attr[s])
        cap = "<small>Held just under 60</small>" if v < 0.6 else ""
        h += f'<tr><td><b>{PLAIN[s]}</b></td><td>{mini(m, "b-mid")}</td><td>{mini(c, "b-mid")}</td><td>{mini(o, "b-mid")}</td><td class="tot"><b>{round(v * 100)}</b>{cap}</td></tr>'
    return ('<figure><p class="fig-t">Every step has a growing market. What separates them is what they teach</p>'
            '<p class="fig-s">The three ingredients of Strategic Industrial Value for each US battery step, out of 100. A total of 60 or more is high.</p>'
            '<table class="stack bart"><thead><tr><th>Step</th><th>The market</th><th>The know-how</th><th>The next technology</th><th>Total value</th></tr></thead><tbody>'
            f'{h}</tbody></table><figcaption>The total is the average of the three, stretched so that an average of 37 scores 60. Know-how scores come from ratings of process skill, workforce and suppliers, and links to other innovation. '
            'Source: AIB Explorer, release of 23 December 2026.</figcaption></figure>')


def fig_duties(reg):
    names = [("none", "No tariffs", "Every step is untaxed"), ("cells_only", "Duties on cells only", "Fence the product"), ("materials_only", "Duties on materials only", "Fence the inputs"),
             ("current", "Today's duties", "December 2026"), ("excess_capacity", "Today's plus the proposed new duties", "The excess-capacity case")]
    top = max(float(reg[k]["buyer_cost_pv"]) for k, *_ in names)
    h = ""
    for k, t, sub in names:
        fed, buy, nat = (float(reg[k][c]) / 1000 for c in ("fiscal_pv", "buyer_cost_pv", "national_cost_pv"))
        w = lambda v: f"{v * 1000 / top * 82:.1f}%"
        buyer = f'<div class="pb"><i class="b-small" style="width:{w(buy)}"></i><span>${buy:.1f}bn</span></div>' if buy else '<div class="pb"><span>$0</span></div>'
        h += (f'<div class="brow duty3"><div class="lab">{t}<small>{sub}</small></div><div><div class="pb"><i class="b-mid" style="width:{w(fed)}"></i><span>${fed:.1f}bn</span></div>{buyer}</div>'
              f'<div class="cum"><span class="ml">Cost to the country </span><b>${nat:.1f}bn</b></div></div>')
    return ('<figure><p class="fig-t">A higher fence moves the bill from taxpayers to buyers, and makes it bigger</p>'
            '<p class="fig-s">Cost of keeping 80% of US cell demand supplied through a one-year cutoff in 2035, under different duties. Present value, 2027 to 2052.</p>'
            '<p class="key"><span class="chip"><i class="y-mid"></i>Federal cost</span><span class="chip"><i class="y-small"></i>Extra cost to battery buyers</span></p>'
            f'<div class="brow duty3 hd"><div>Duties</div><div></div><div class="cum">Cost to the country</div></div><div class="bars">{h}</div>'
            '<figcaption>The cost to the country is not the sum of the two bars. It nets out tariff revenue and money that passes to US producers, and adds real extra costs. Source: PAM, results of 29 December 2026.</figcaption></figure>')


GATE = {"Extraction": "Steady prices", "Refining": "A committed buyer", "Components": "A committed buyer", "Assembly": "A committed buyer",
        "Deployment": "Market rules that pay storage", "Recovery": "A supply of old batteries"}


def fig_barriers(p):
    h = ""
    for s in STAGES:
        c = p[s]
        low = c["gate"] < 0.25
        h += (f'<tr><td><b>{PLAIN[s]}</b><small>{c["n"]} policies</small></td><td>{mini(c["intensity"] / 100, "b-gray")}</td><td>{mini(c["strength"] / 100, "b-mid")}</td>'
              f'<td>{GATE[s]}: <b>{round(c["gate"] * 100)}% covered</b>{"<small>Below 25%, so strength is capped at 50</small>" if low else ""}</td></tr>')
    return ('<figure><p class="fig-t">Refining gets plenty of policy, and far less out of it than cells do</p>'
            '<p class="fig-s">How much policy there is (intensity), how well it fits the barriers (strength), and how far it covers each step\'s must-have. Out of 100.</p>'
            '<table class="stack bart ipst"><thead><tr><th>Step</th><th>Intensity</th><th>Strength</th><th>The must-have, and how far policy covers it</th></tr></thead><tbody>'
            f'{h}</tbody></table><figcaption>Draft scores from unreviewed records. Our confidence in them is low, or insufficient for pack parts and recycling. Source: Industrial Policy Strength, method 0.10.0, run on 28 December 2026.</figcaption></figure>')


def fig_ladder(lad):
    top, h, prev = max(lad.values()), "", None
    for k, v in lad.items():
        step = "" if prev is None else f"+${v - prev:.1f}bn"
        lab = f"{k}% of cells" + ("<small>What we would keep with no new money</small>" if prev is None else "")
        bar = f'<div class="pb"><i class="b-mid" style="width:{v / top * 84:.1f}%"></i><span>${v:.1f}bn</span></div>' if v else '<div class="pb"><span>$0</span></div>'
        h += f'<div class="brow duty3"><div class="lab">{lab}</div><div>{bar}</div><div class="cum"><span class="ml">Cost of this step </span>{step}</div></div>'
        prev = v
    return ('<figure><p class="fig-t">Keeping up to 60% of cells is fairly cheap. Each step after that costs far more</p>'
            '<p class="fig-s">Least federal cost of keeping each share of US cell demand supplied through a one-year Chinese cutoff in 2035. Present value, 2027 to 2052.</p>'
            f'<div class="brow duty3 hd"><div>Cells kept</div><div>Total federal cost</div><div class="cum">Cost of this step</div></div><div class="bars">{h}</div>'
            '<figcaption>Goods are priced without duties. Read the shares as upper limits, because PAM leaves out some inputs. Source: PAM, results of 29 December 2026.</figcaption></figure>')


CHOICE = {"compete_partner": "Partner", "secure_input": "Secure", "compete_preserve": "Preserve", "deploy_medium": "Medium priority", "compete_catch_up": "Catch Up"}


def tab_scores(cell, p):
    n = lambda v: "not measured" if v is None else str(round(v * 100))
    pc = lambda v: "not measured" if v is None else f"{round(v * 100)}%"
    h = ""
    for s in STAGES:
        c, i = cell[s], p[s]
        dep = s == "Deployment"
        h += (f'<tr><td><b>{PLAIN[s]}</b><small>{CHOICE[c["variant"]]}</small></td><td>{n(c.get("need"))}</td><td>{"not used" if dep else n(c["prize"]["value"])}</td><td>{"not used" if dep else n(c.get("cp"))}</td>'
              f'<td>{"not used" if dep else pc(c.get("coercive_top_share"))}</td><td>{"not used" if dep else pc(c.get("coercive_import_share"))}</td><td>{"not used" if dep else pc(c.get("trusted_share"))}</td>'
              f'<td>{round(i["strength"])}<small>{round(i["strength_lower"])} to {round(i["strength_upper"])}</small></td><td>{round(i["intensity"])}</td></tr>')
    return ('<div class="scroll"><table class="stack scores"><thead><tr><th>Step and choice</th><th>Need</th><th>Value</th><th>Position</th><th>Largest hostile supplier, share of world supply</th>'
            f'<th>Hostile share of US imports</th><th>Trusted partners\' share of world supply</th><th>IPS strength and range</th><th>IPS intensity</th></tr></thead><tbody>{h}</tbody></table></div>')


CSS = """
.y-small{fill:var(--orange);background:var(--orange)}.y-mid{fill:var(--blue);background:var(--blue)}.y-large{fill:var(--olive);background:var(--olive)}
.b-small{background:var(--orange)}.b-mid{background:var(--blue)}.b-gray{background:var(--gray)}
.yards{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:0 34px}.yardcol svg{display:block;width:100%;height:auto;margin:2px 0 8px}.yardcol h3{margin:0;font-size:20px}.yardcol p{margin:0 0 7px;font-size:15px;line-height:1.45}.yardcol .yf{font-weight:500;color:var(--head);font-size:16px}
.ground{stroke:var(--head);stroke-width:2}.gate{stroke:var(--mute);stroke-width:4;fill:none}
.chip{white-space:nowrap;font-weight:500;color:var(--head)}.chip i{display:inline-block;width:12px;height:12px;border-radius:2px;margin-right:6px;vertical-align:-1px}.fig-s .chip{margin-right:18px}
.tree{counter-reset:t;list-style:none;padding:0;max-width:none;margin:0;border-top:1px solid var(--rule)}.tree li{counter-increment:t;display:grid;grid-template-columns:minmax(0,1.1fr) minmax(0,1fr);gap:4px 34px;border-bottom:1px solid var(--rule);padding:13px 0 13px 46px;margin:0;position:relative}.tree li::before{content:counter(t);position:absolute;left:0;top:9px;font:500 26px/1.2 Roboto,Arial,sans-serif;color:var(--orink)}.tree b{color:var(--head)}.tree li span{display:block;font-size:15px;color:var(--sec)}.tree li .chip{display:inline;font-size:16px;color:var(--head)}.ans p{margin:0 0 4px;font-size:15.5px}
.scroll{margin-bottom:18px}.stack td:first-child{overflow-wrap:break-word}.bart{table-layout:fixed}.bart td{vertical-align:middle}.bart .mini{display:inline-block;width:calc(100% - 46px);height:14px;vertical-align:middle}.mini i{display:block;height:14px;border-radius:0 4px 4px 0}.mv{display:inline-block;width:38px;padding-left:8px;font-variant-numeric:tabular-nums}.bart th:first-child{width:18%}.bart .tot{width:17%;font-size:17px}.bart .tot small{font-size:13px}.ipst th:last-child{width:34%}
.brow.duty3{grid-template-columns:270px minmax(0,1fr) 150px}.pb{display:flex;align-items:center;gap:8px;height:20px}.pb i{height:14px;border-radius:0 4px 4px 0;flex:none}.pb span{font-size:14.5px;font-weight:500;white-space:nowrap}.hd{border:0;padding:0 0 4px;font-size:14px;color:var(--mute)}.cum b{color:var(--ink);font-size:16px}.ml{display:none}
.test td.hit{box-shadow:inset 4px 0 0 var(--orange);padding-left:12px;font-weight:500}.test td{padding-left:12px}.test th{padding-left:12px}.test td:first-child,.test th:first-child{padding-left:0}th small{display:block;font-weight:400;color:var(--mute);font-size:13px}
.yard td:first-child,.pack td:first-child{width:15%}.note{font-size:14.5px;color:var(--mute)}
nav .in{gap:15px;font-size:14px}dl{max-width:76ch;margin:0 0 14px}dt{font-weight:500;color:var(--head);margin-top:9px}dd{margin:0}.src{font-size:14.5px}ol>li{padding-left:4px}
@media screen and (max-width:760px){.yards{grid-template-columns:minmax(0,1fr);gap:26px}.yardcol svg{max-width:340px}.brow.duty3{grid-template-columns:minmax(0,1fr)}.hd{display:none}.ml{display:inline}.tree li{grid-template-columns:minmax(0,1fr)}}
@media screen and (max-width:600px){.stack td:first-child{padding-inline-start:0;font-size:16px}.stack td:first-child::before{content:none}.stack{font-size:14.5px}.bart th:first-child,.bart .tot,.yard td:first-child,.pack td:first-child{width:auto}.test td{padding-inline-start:8em}.test td:first-child{padding-inline-start:0}.test td.hit{padding-inline-start:8em;box-shadow:none;border-inline-start:4px solid var(--orange)}.test td.hit::before{margin-inline-start:calc(-8em + 6px)}.stack td::before{font-size:13px}.stack td[data-l=""]::before{content:none}}
@media print{.yardcol p,.tree li span,.ans p{font-size:8.8pt}.yardcol h3{font-size:11pt}.yardcol svg{width:86%}.tree li{padding:6px 0 6px 30px}.tree li::before{font-size:16pt;top:3px}.pb{height:13px}.pb i,.mini i,.bart .mini{height:9px}.pb span{font-size:8.6pt}.brow.duty3{grid-template-columns:200px minmax(0,1fr) 110px}.hd{font-size:8.4pt}.scroll{margin-bottom:9px}.yardcol svg{margin-bottom:3px}.yards{gap:0 20px}.test td,.test th{padding-left:8px}.test td:first-child,.test th:first-child{padding-left:0}th small{font-size:7.7pt}.tree li .chip,.yardcol .yf{font-size:9.6pt}.bart .tot small{font-size:7.7pt}dl{max-width:none;columns:2;column-gap:28px}dt{break-after:avoid}dd{break-inside:avoid}.note,.src{font-size:8.4pt}.stack .tot{font-size:10pt}dt{margin-top:4px}.cum b{font-size:9pt}.lab small{display:inline;margin-left:6px}.scores td:first-child{min-width:27mm}}
"""

LABELS = """<script>document.querySelectorAll('table.stack').forEach(t=>{const h=[...t.querySelectorAll('thead th')].map(x=>x.firstChild?x.firstChild.textContent.trim():'');t.querySelectorAll('tbody tr').forEach(r=>[...r.cells].forEach((c,i)=>c.dataset.l=h[i]||''))})</script>"""


def build():
    src = STYLE.read_text(encoding="utf-8")
    style = src[src.index("<style>") + 7:src.index("</style>")]
    a = src.index('<svg class="logo"')
    logo = src[a:src.index("</svg>", a) + 6]
    cell, attr, p = cells(), attributes(), ips()
    body = (NOTE / "body.html").read_text(encoding="utf-8")
    fill = {"LOGO": logo, "FIG_YARDS": fig_yards(), "FIG_TREE": fig_tree(), "FIG_VALUE": fig_value(cell, attr), "FIG_DUTIES": fig_duties(regimes()),
            "FIG_BARRIERS": fig_barriers(p), "FIG_LADDER": fig_ladder(ladder()), "TAB_SCORES": tab_scores(cell, p)}
    for k, v in fill.items():
        assert body.count("{{" + k + "}}") == 1, k
        body = body.replace("{{" + k + "}}", v)
    assert "{{" not in body
    head = ('<!DOCTYPE html>\n<html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1"><title>How NEIS thinks</title>\n'
            '<meta name="claude:search" content="' + html.escape("NEIS methodology note for lay readers. Works through the US battery supply chain step by step: small, medium and large yards, what is strategic and what is not, "
            "a capability worth preserving, the costs of too high a fence, and which policy fits when, at what size and on what terms.") + '">\n'
            '<link rel="preconnect" href="https://fonts.googleapis.com"><link rel="preconnect" href="https://fonts.gstatic.com" crossorigin><link rel="stylesheet" href="https://fonts.googleapis.com/css2?family=Roboto:wght@400;500;700&display=swap">\n'
            f"<style>{style}{CSS}</style></head>\n<body>\n")
    out = NOTE / "index.html"
    out.write_text(head + body + LABELS + "\n</body></html>\n", encoding="utf-8", newline="\n")
    print(out.relative_to(ROOT), out.stat().st_size, "bytes")


if __name__ == "__main__":
    build()
