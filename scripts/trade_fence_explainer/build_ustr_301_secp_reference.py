"""Reference tables for the 25 November 2026 USTR determinations and proposed actions in the 14 Section 301
investigations into structural excess capacity and production in manufacturing sectors (SECP).

Writes, under data/reference/trade_fence_explainer/:
  ustr_301_excess_capacity_2026-11-25.csv             one row per economy (16: the 14 determinations, Mexico and Norway
                                                      without one): proposed rates, the rule the rate is net of, the
                                                      alternative rate, exemptions, dates, agreement, sources
  ustr_301_excess_capacity_rationales_2026-11-25.csv  one row per economy x rationale
  ustr_third_country_china_rationale.csv              which determinations treat third-country Chinese/NME investment,
                                                      inputs or transshipment as part of the problem (with a quote)
The rates and rules are transcribed from section V of each pre-publication Federal Register notice (FRN) in
data/raw/ustr_301_secp_2026-11-25/ (downloaded from the USTR press release of 25 November 2026); the annex counts come
from ustr_301_excess_capacity_hts.csv (fetch_ustr_301_secp.py). Run from the repository root after that script."""
import collections
import csv
import os
import re

RAW = os.path.join('data', 'raw', 'ustr_301_secp_2026-11-25')
REF = os.path.join('data', 'reference', 'trade_fence_explainer')
PR = 'https://ustr.gov/about/policy-offices/press-office/press-releases/2026/november/ustr-makes-determinations-and-proposes-actions-14-section-301-investigations-relating-structural'
U = 'https://ustr.gov/sites/default/files/files/Press/Releases/2026/'
S232 = ('articles of aluminum, of steel or of copper, or derivative aluminum or steel articles; passenger vehicles and light trucks '
        'and their parts; medium- and heavy-duty vehicles and their parts; wood products; patented pharmaceutical articles; '
        'semiconductor articles (exemption (1) of the notice)')
ANNEX_REASONS = ('raw materials whose taxation could make domestic supply unavailable; products whose taxation could cause '
                 'economy-wide disruption; products that cannot be grown or produced in sufficient quantities in the United '
                 'States or obtained elsewhere; articles where tariffs may not contribute to eliminating the practices (one '
                 'list, the reason is not given per line)')

# economy: (name, ISO3 codes in the trade data, base rate, base rule, high rate, high rule, deal rate, agreement,
#           FRN file, report file). Rules: mfn_301 = net of MFN rates and existing Section 301 tariffs (total = max(rate,
#           MFN + existing 301)); s301 = net of existing Section 301 tariffs (added = max(0, rate - existing 301), on top
#           of MFN); fl301 = China: net of the Section 301 forced-labour duty (91 FR 47318) only.
E = {
    'BGD': ('Bangladesh', 'BGD', 18, 's301', 20, 's301', None, 'Agreement on Reciprocal Trade (9 Feb 2026)', 'Bangladesh%20FRN.pdf', 'Bangladesh%20Report.pdf'),
    'KHM': ('Cambodia', 'KHM', 18, 's301', 25, 's301', None, 'Agreement on Reciprocal Trade', 'Cambodia%20FRN.pdf',
            'USTR%20Report%20in%20the%20Section%20301%20Investigation%20Acts%20Policies%20and%20Practices%20of%20Cambodia%20Relating%20to%20Structural%20Excess%20Capacity%20and%20Production%20in%20Manufacturing%20Sectors.pdf'),
    'CHN': ('China', 'CHN', 20, 'fl301', 40, 'fl301', None, 'Kuala Lumpur Joint Arrangement (30 Oct 2025; 20% rate, EO 14358)', 'China%20FRN.pdf', 'SECP%20301%20China%20report.pdf'),
    'EU': ('European Union', 'EU27', 15, 'mfn_301', 20, 'mfn_301', None, 'US-EU Framework Agreement on Reciprocal, Fair, and Balanced Trade', 'EU%20FRN.pdf',
           'USTR%20Report%20in%20Section%20301%20Investigation%20of%20Structural%20Excess%20Capacity%20and%20Production%20in%20the%20EU.pdf'),
    'IND': ('India', 'IND', 25, 's301', 25, 's301', 17, 'None in force; 17% if an Agreement on Reciprocal Trade is reached', 'India%20FRN.pdf',
            'USTR%20Report%20Sec.%20301%20Investigation%20Acts%20Policies%20Practices%20INDIA%20relating%20to%20Struc%20Excess%20Cap%20and%20Prod%20in%20Mfr%20Sectors.pdf'),
    'IDN': ('Indonesia', 'IDN', 18, 's301', 25, 's301', None, 'Agreement on Reciprocal Trade', 'Indonesia%20FRN.pdf', '301%20SECP%20Report%20Indonesia%20Final.pdf'),
    'JPN': ('Japan', 'JPN', 15, 'mfn_301', 20, 'mfn_301', None, 'US-Japan framework agreement (EO 14345, 4 Sep 2025)', 'Japan%20FRN%20Final.pdf',
            'Japan_Section%20301_Structural%20Excess%20Capacity%20and%20Production.pdf'),
    'KOR': ('Korea', 'KOR', 15, 'mfn_301', 25, 'mfn_301', None, 'Korea Strategic Trade and Investment Deal', 'Korea%20FRN.pdf',
            'Korea_Section%20301_Structural%20Excess%20Capacity%20and%20Production.pdf'),
    'MYS': ('Malaysia', 'MYS', 18, 's301', 25, 's301', None, 'Agreement on Reciprocal Trade (26 Oct 2025)', 'Malaysia%20FRN.pdf', '301%20SECP%20Report%20Malaysia.pdf'),
    'SGP': ('Singapore', 'SGP', 20, 's301', 20, 's301', 10, 'None; 10% if an Agreement on Reciprocal Trade or other responsive negotiation', 'Singapore%20FRN%20Signed%2011.2025.pdf',
            'Singapore_Section%20301_Structural%20Excess%20Capacity%20and%20Production.pdf'),
    'CHE': ('Switzerland', 'CHE', 15, 'mfn_301', 20, 'mfn_301', None, 'US-Switzerland-Liechtenstein Framework Agreement (14 Nov 2025)', 'Switzerland%20FRN.pdf', 'Switzerland%20Report.pdf'),
    'TWN': ('Taiwan', 'TWN', 15, 'mfn_301', 25, 's301', None, 'US-Taiwan Agreement on Reciprocal Trade', 'Taiwan%20FRN.pdf', 'Taiwan%20301%20Report.pdf'),
    'THA': ('Thailand', 'THA', 18, 's301', 25, 's301', None, 'Framework for an Agreement on Reciprocal Trade', 'Thailand%20FRN.pdf', 'Thailand%20Report%20Full.pdf'),
    'VNM': ('Vietnam', 'VNM', 35, 's301', 35, 's301', 20, 'None; 20% if an Agreement on Reciprocal Trade is reached', 'Vietnam%20FRN%20Final%20Signed.pdf',
            '301%20SECP%20Report%20Vietnam%20Final.pdf'),
}
RULE_TEXT = {'mfn_301': 'net of MFN rates and existing Section 301 tariffs', 's301': 'net of existing Section 301 tariffs',
             'fl301': 'net of the Section 301 forced-labour duty (91 FR 47318, 28 Jul 2026) only; other Section 301 duties stack'}

# rationale codes per economy, from the press release's list of unreasonable acts, policies and practices and section II/III
# of each notice
R = {
    'BGD': ['industrial_policy_targets', 'production_subsidies', 'labor', 'financial_repression', 'nme_imports', 'nme_fdi'],
    'KHM': ['industrial_policy_targets', 'export_orientation', 'nme_fdi', 'chinese_investment_ownership', 'nme_imports', 'labor'],
    'CHN': ['industrial_policy_targets', 'production_subsidies', 'preferential_finance', 'state_owned_enterprises', 'forced_technology_transfer',
            'ip_theft', 'labor', 'environment', 'financial_repression', 'currency', 'third_country_capacity'],
    'EU': ['industrial_policy_targets', 'export_credit', 'market_access_barriers', 'preferential_finance', 'nme_imports', 'nme_fdi'],
    'IND': ['industrial_policy_targets', 'labor', 'financial_repression', 'market_access_barriers', 'nme_imports', 'nme_fdi'],
    'IDN': ['industrial_policy_targets', 'export_orientation', 'labor', 'nme_imports', 'nme_fdi', 'financial_repression', 'local_content_downstreaming'],
    'JPN': ['industrial_policy_targets', 'financial_repression', 'production_subsidies', 'labor', 'nme_imports', 'nme_fdi'],
    'KOR': ['industrial_policy_targets', 'preferential_finance', 'nme_imports', 'nme_fdi'],
    'MYS': ['industrial_policy_targets', 'export_orientation', 'preferential_finance', 'nme_imports', 'nme_fdi', 'labor'],
    'SGP': ['industrial_policy_targets', 'financial_repression', 'suppressed_consumption', 'labor', 'production_subsidies', 'nme_imports', 'nme_fdi'],
    'CHE': ['currency', 'production_subsidies', 'energy_cost_support', 'nme_imports', 'nme_fdi'],
    'TWN': ['industrial_policy_targets', 'production_subsidies', 'preferential_finance', 'nme_imports', 'financial_repression', 'russian_feedstock', 'labor'],
    'THA': ['industrial_policy_targets', 'export_orientation', 'market_access_barriers', 'preferential_finance', 'labor', 'nme_imports', 'nme_fdi'],
    'VNM': ['industrial_policy_targets', 'land_planning', 'labor', 'financial_repression', 'preferential_finance', 'price_regulation', 'nme_fdi',
            'nme_imports', 'transshipment'],
}
SECTORS = {'BGD': 'ready-made garments and apparel', 'KHM': 'apparel, solar, tires', 'CHN': 'steel, semiconductors, solar, batteries, autos and 20 others',
           'EU': 'automotive, chemicals, pharmaceuticals', 'IND': 'pharmaceuticals and medical devices, steel, solar, ICT',
           'IDN': 'textiles and apparel, mining and metals, renewable energy', 'JPN': 'autos, steel, semiconductors, optical fibre',
           'KOR': 'automotive, semiconductors, petrochemicals', 'MYS': 'ICT, automotive', 'SGP': 'electronics and semiconductors, health, petrochemicals',
           'CHE': 'pharmaceuticals, steel, chemicals', 'TWN': 'electronics, semiconductors, telecommunications',
           'THA': 'electronics, automobiles, machinery, electrical equipment', 'VNM': 'textiles, apparel, footwear, shipbuilding, cement, ICT'}


def frn_text(code):
    t = open(os.path.join(RAW, f'{code}_FRN.txt'), encoding='utf-8').read().replace('�', "'")
    t = t.encode('ascii', 'replace').decode('ascii')
    return re.sub(r'\s*\n\s*', ' ', t)


def main():
    hts = list(csv.DictReader(open(os.path.join(REF, 'ustr_301_excess_capacity_hts.csv'), encoding='utf-8')))
    n = collections.Counter((r['economy_code'], r['annex']) for r in hts)
    common = set.intersection(*[{r['hts'] for r in hts if r['economy_code'] == e} for e in E if e != 'CHN'])
    rows = []
    for code, (name, iso, rb, ruleb, rh, ruleh, rd, agr, frn, rep) in E.items():
        own = {r['hts'] for r in hts if r['economy_code'] == code and r['annex'] != 'annex_a' or (code != 'CHN' and r['economy_code'] == code)}
        t = frn_text(code)
        ex232 = 'currently subject to tariffs under Section 232' in t
        rows.append({
            'economy_code': code, 'economy': name, 'iso3_in_trade_data': iso,
            'investigation': f'Section 301 investigation of the acts, policies and practices of {name} relating to structural excess capacity and production in manufacturing sectors (initiated 11 Mar 2026)',
            'determination_date': '2026-11-25', 'determination': 'affirmative: unreasonable, burdens or restricts US commerce, actionable under Section 301(b)',
            'action_status': 'proposed action for public comment', 'in_force': 'FALSE', 'effective_date': 'not stated (proposed)',
            'proposed_treatment': ('up to 20% on goods not in the annexes, up to 10% on Annex A goods, Annex B goods exempt' if code == 'CHN'
                                   else f'up to {rb}% on all goods except the exemptions' if code != 'EU' else '15% on all goods except the exemptions'),
            'rate_base_pct': rb, 'rule_base': ruleb, 'rule_base_text': RULE_TEXT[ruleb],
            'rate_annex_a_pct': 10 if code == 'CHN' else '',
            'rate_high_pct': rh if rh != rb or code in ('IND', 'SGP', 'VNM') else rh, 'rule_high': ruleh,
            'high_case_text': ('up to 40% net of the forced-labour duty on all goods of China' if code == 'CHN'
                               else 'no higher rate proposed; the headline rate is the ceiling' if code in ('IND', 'SGP', 'VNM')
                               else f'up to {rh}%, {RULE_TEXT[ruleh]}, if consultations and commitments are judged unsatisfactory'),
            'rate_if_agreement_pct': rd or '',
            'stacking_mfn': 'counted inside the rate (total = max(rate, MFN + existing 301))' if ruleb == 'mfn_301' else 'on top of MFN',
            'stacking_existing_301': 'netted: the forced-labour 301 duty only; 2018 and four-year-review 301 duties stack' if code == 'CHN' else 'netted (added duty = rate - existing 301, floor 0)',
            'stacking_232': 'no Section 232 exemption in the notice: stacks on Section 232' if code == 'CHN' else 'listed Section 232 goods exempt (no stacking)',
            'stacking_other_ch99': 'not addressed in the notice (Section 338, AD/CVD and other Chapter 99 duties assumed to stack)',
            'section_232_exempt': 'FALSE' if code == 'CHN' else str(ex232).upper(),
            'section_232_categories': '' if code == 'CHN' else S232,
            'annex_exempt_provisions': n[(code, 'annex_b')] if code == 'CHN' else n[(code, 'annex')] + n[(code, 'annex_a')],
            'annex_reduced_rate_provisions': n[(code, 'annex_a')] if code == 'CHN' else 0,
            'annex_extra_vs_common_list': '' if code == 'CHN' else len({r['hts'] for r in hts if r['economy_code'] == code} - common),
            'annex_reasons': ('Annex A: the common list of raw materials etc. at 10%; Annex B: US-China Board of Trade 30-for-30 list, exempt' if code == 'CHN' else ANNEX_REASONS),
            'other_exemptions': 'informational materials, donations, accompanied baggage; certain agglomerated iron ores and concentrates' if code != 'CHN' else 'Annex B',
            'polysilicon_232_exempt': 'FALSE (the Section 232 polysilicon action of 6 Aug 2026, effective 4 Dec, is not among the listed categories)',
            'agreement_referenced': agr, 'comment_deadline': '2027-01-05', 'hearing_date': '2027-01-25', 'sectors_named': SECTORS[code],
            'frn_url': U + frn, 'report_url': U + rep, 'press_release_url': PR,
            'implementation_notes': ('"Up to": final rates may be lower. Pre-publication FRN; Federal Register citation pending. '
                                     + ('The deal rate would replace the headline rate if an agreement is reached. ' if rd else '')
                                     + ('Annex A rate read as net of the forced-labour duty, like the headline rate (the notice is not explicit). ' if code == 'CHN' else '')
                                     + ('MFN read as the 2024 applied duty rate (KORUS preferences included). ' if code == 'KOR' else '')),
        })
    for code, name in (('MEX', 'Mexico'), ('NOR', 'Norway')):
        rows.append({'economy_code': code, 'economy': name, 'iso3_in_trade_data': code, 'determination_date': '2026-11-25',
                     'determination': 'no determination made at this time', 'action_status': 'investigation open, no action proposed', 'in_force': 'FALSE',
                     'press_release_url': PR})
    keys = list(rows[0].keys())
    with open(os.path.join(REF, 'ustr_301_excess_capacity_2026-11-25.csv'), 'w', newline='', encoding='utf-8') as f:
        w = csv.DictWriter(f, fieldnames=keys)
        w.writeheader()
        for r in rows:
            w.writerow({k: r.get(k, '') for k in keys})
    with open(os.path.join(REF, 'ustr_301_excess_capacity_rationales_2026-11-25.csv'), 'w', newline='', encoding='utf-8') as f:
        w = csv.writer(f)
        w.writerow(['economy_code', 'economy', 'rationale', 'source'])
        for code, rs in R.items():
            for r in rs:
                w.writerow([code, E[code][0], r, PR])
    # third-country China/NME rationale: regex flags on the notice's findings (sections I-IV) with one quote each
    out = []
    for code in E:
        t = frn_text(code)
        body = t[:t.find('V. Proposed Action')]
        sents = re.split(r'(?<=[.])\s+(?=[A-Z])', body)
        nme = r'\b(PRC|China|Chinese|non-market|NME|NMEs)\b'
        def first(pat):
            for s in sents:
                if re.search(nme, s) and re.search(pat, s, re.I):
                    return s.strip()[:400]
            return ''
        q_fdi = first(r'\b(FDI|foreign direct investment|invest(ment|ors?)?)\b')
        q_inp = first(r'\binputs?\b|intermediate')
        q_own = first(r'\b(owned|ownership|subsidiar)')
        q_trs = first(r'transship')
        out.append({'economy_code': code, 'economy': E[code][0],
                    'nme_fdi_cited': str(bool(q_fdi) or 'nme_fdi' in R[code]).upper(), 'nme_inputs_cited': str(bool(q_inp)).upper(),
                    'chinese_ownership_cited': str(bool(q_own)).upper(), 'transshipment_cited': str(bool(q_trs) or 'transshipment' in R[code]).upper(),
                    'battery_mentions': len(re.findall(r'batter', body, re.I)), 'solar_mentions': len(re.findall(r'solar', body, re.I)),
                    'quote_fdi': q_fdi, 'quote_inputs': q_inp, 'quote_ownership': q_own, 'source': E[code][8] and U + E[code][8]})
    with open(os.path.join(REF, 'ustr_third_country_china_rationale.csv'), 'w', newline='', encoding='utf-8') as f:
        w = csv.DictWriter(f, fieldnames=list(out[0].keys()))
        w.writeheader()
        w.writerows(out)
    print('wrote 3 tables;', len(rows), 'economies')


if __name__ == '__main__':
    main()
