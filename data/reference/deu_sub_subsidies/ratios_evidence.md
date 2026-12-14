# Germany, Laender and municipal ledger: subsidy-ratio evidence (CEEPR RC-2026-10)

Grants count at 100% of the amount awarded. Loans and guarantees count at their below-market element, or at the realised loss when a guarantee is called. Equity bought on the same terms as private co-investors counts at 0. Items marked "verify" are not fully confirmed.

## 1. Landesfoerderbank and Land loans and guarantees: TAM evidence

The EU State Aid Transparency Award Module (TAM) reports both a nominal amount and an aid element for loans and guarantees. Source: the Germany TAM pulls of 2026-11-30 (aid element at least EUR 10m, plus loans and guarantees with nominal at least EUR 10m), filtered to Land granting authorities. Script: `tools/totals.py`.

| Land lender / guarantor | Instrument | Rows | Nominal EUR m | Aid element EUR m | Aid / nominal |
|---|---|---|---|---|---|
| L-Bank Baden-Wuerttemberg (resource-efficiency, Kombi, innovation and climate-premium loans, 2018-26) | loan | 22 | 321.0 | 13.1 | 1.5-7.0% (mean 4.1%) |
| LfA Foerderbank Bayern, ordinary soft loan | loan | 1 | 25.0 | 1.3 | 5.1% |
| LfA Foerderbank Bayern, COVID / TCF soft loans | loan | 5 | 62.5 | 4.3 | 4.9-13.1% |
| WIBank (Hessen Fonds large loans) | loan | 1 | 10.6 | 0.39 | 3.7% |
| Land NRW Finanzministerium (Landesbuergschaften: GS Recycling, DK Zinc Recycling, WestSurf) | guarantee | 3 | 67.4 | 4.7 | 5.4-7.9% |
| Hessen Finanzministerium (stadium guarantee) | guarantee | 1 | 15.0 | 0.81 | 5.4% |
| LfA Bayern, ordinary guarantees | guarantee | 2 | 45.0 | 24.3 | 7.9% and 100% (COVID-era) |
| Lower Saxony (Meyer Werft, TCF) | guarantee | 1 | 326.0 | 293.4 | 90% (rescue-type) |
| LfA Bayern / L-Bank, COVID and TCF guarantees | guarantee | 5 | 125.4 | 56.6 | 7.1-100% |

How to read the table:

- Ordinary Land promotional loans (GBER terms) carry an aid element of about **2-7%** of nominal. L-Bank's lending clusters at 3.5-5%.
- Ordinary Land guarantees (Landesbuergschaften) carry about **5-8%**.
- COVID, TCF and rescue entries often book the full nominal as aid element (a reporting convention under the Temporary Frameworks), so they are not a guide to economic cost.
- These ratios match the federal evidence in `deu_subsidies/ratios_evidence.md` (KfW 6.4%, federal parallel guarantees 4.9%).

Terms behind the numbers:

- **L-Bank** loans are priced at the L-Bank refinancing rate plus a risk-class margin. The subsidy is a rate cut below that price, a repayment-free start period, and for some products a repayment grant (Tilgungszuschuss, for example the climate premium in SA.111227).
- **LfA, NRW.BANK, NBank, IB.SH, SAB, ILB and the other Landesfoerderbanken** run comparable on-lending programmes. Their aid elements in TAM are rarely above EUR 10m, so few appear in the pull.
- **Landesbuergschaften** carry a guarantee fee, typically about 0.5-1.5% a year (assumption, verify against the Land guarantee guidelines). The aid element is the gap between that fee and a market fee under the Commission's guarantee notice.

## 2. Northvolt Heide: losses to Schleswig-Holstein

| Item | Amount | Status in this ledger |
|---|---|---|
| TCTF grant, Land share of EUR 700m (TAM SA.107936) | ~EUR 137m (Bund ~EUR 564m) | cancelled; reported unpaid (verify) |
| KfW convertible bond (Wandelanleihe) | EUR 600m; Bund and Land each guaranteed half | |
| SH counter-guarantee to the Bund | EUR 300m (Gewaehrleistungserklaerung, Feb 2024) | `announced` (see below) |
| Bund payment to KfW after the March 2025 bankruptcy | ~EUR 600m + ~EUR 20m interest and costs | |
| SH payment to the Bund | EUR 300m, financed with extra borrowing | `disbursed_amount` = 300m |
| Recovered in the Lyten sale (Bund + Land together) | EUR 153m; up to a further mid-double-digit EUR m possible | |
| SH net loss | "more than EUR 200m" (press, Landtag); ~EUR 233m if SH bears half of costs and recoveries (estimate) | |
| Further EUR 202m guarantee in the EU approval | issuance not found | `announced` |

**Realised loss ratio.** SH loses (300 + ~10 - ~76.5) / 300 ≈ **78%** of its guarantee. The ratio falls to about 66% if the further recovery arrives. The proposed ratio is **0.75**, the same as the federal ledger.

**Double-count rule.** The federal ledger's KfW convertible-note row holds the full EUR 600m at 0.75, which includes SH's half. So the SH guarantee is recorded as `announced`, not counted. If the federal row is cut to EUR 300m, switch the SH row to `binding` at 0.75. That counts about EUR 225-233m to the Land.

**Political record.** A former minister said in May 2026 that the Land acted with "gross negligence". The Landtag opposition asked the Landesrechnungshof for a special report (verify whether it was published). Sources: schleswig-holstein.de (Vereinbarung NV, Feb 2024), Landtag SH Drucksachen 20/1656 and 20/3050, Boersen-Zeitung and t-online coverage, Bundestag Drucksache 21/4927 (federal side).

## 3. Other ratios used

| Instrument / case | Ratio | Basis |
|---|---|---|
| Grants (Land budgets; Land share of IPCEI, GRW, TCTF) | 1.00 | Face value at award |
| Land promotional loans (Landesfoerderbanken, GBER) | **0.05** (range 0.02-0.07) | TAM evidence in section 1. No Land loan rows are in this ledger yet, so the ratio is for future rows. |
| Land guarantees (Landesbuergschaften, ordinary) | **0.07** (range 0.05-0.08) | TAM evidence in section 1. Applied to the GS Recycling and DK Zinc guarantees and the LfA guarantee to Kraftwerk Obernburg. TAM books the Obernburg guarantee at 100% under the TCF, but economic cost is far lower. |
| Called guarantees | realised loss / face | Northvolt SH counter-guarantee 0.75 |
| Land equity at market terms (EnBW rights issue 2025, Berlin grid and heat purchases, Hamburg heat buy-back) | **0.00** | Same price as other shareholders, or a negotiated purchase of a regulated asset |
| Hamburg Waerme buy-back, sensitivity | ~0.32 of price (~EUR 228m) | The 2014 option price of EUR 950m sat above a later HGV valuation of ~EUR 645m. The premium went to the seller, Vattenfall, so it is not a production subsidy; shown only as a sensitivity. |
| GRW (Bund-Laender joint task) | Land half = 0.5 × aid element | GRW is financed 50:50 by Bund and Land. The federal half is in neither ledger (federal ledger gap). |
| IPCEI | Land share = TAM combined − federal ledger 70% | 70:30 Bund/Laender rule, per-project split unverified |

## 4. Gaps in ratio evidence

- Few Landesfoerderbank loans have aid elements of at least EUR 10m. NRW.BANK, NBank, SAB, ILB, IB.SH and TAB energy loans (for example NRW.BANK.Effizienzkredit, SAB Sachsenkredit Energie und Speicher) do not appear in the pull. Lowering the TAM threshold to EUR 1m would add them, but the export then needs the emailed form.
- No Land guarantee or loan to a battery or hydrogen project was found in TAM apart from Northvolt. Some co-funded deals may use Land guarantees below the threshold (verify).
- Landesfoerderbank annual reports were not read. The TAM aid elements stand in for them.
