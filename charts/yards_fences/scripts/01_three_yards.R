# Figure 1: three yards, variable fences (conceptual framework diagram), versions A and B (IO).
# Run from the worktree root:  YF_SKIP_PDF=1 Rscript charts/yards_fences/scripts/01_three_yards.R
# Inputs: config/posture_policy_design.csv (OSI policy design: fence/gate levels and instruments), read only to verify
# that every instrument named on the diagram is one OSI's policy design lists. No other data: the figure is conceptual.

local({
  fa <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  here <- if (length(fa)) dirname(normalizePath(sub("^--file=", "", fa[1]), winslash = "/")) else file.path(getwd(), "charts", "yards_fences", "scripts")
  source(file.path(here, "lib_render.R"), local = globalenv())
})
source(file.path(YF_DIR, "R", "fig01_three_yards.R"))
yf_figure("fig01")

ppd <- yf_csv("repo", "config", "posture_policy_design.csv")
inst <- fig01_check_sources(ppd)
if (any(nzchar(inst$problem))) stop("Figure 1 instruments not found in OSI policy design: ",
                                    paste(inst$key[nzchar(inst$problem)], inst$problem[nzchar(inst$problem)], collapse = "; "))
ct <- fig01_content(inst)
utils::write.csv(inst, yf_processed("fig01_instrument_check.csv"), row.names = FALSE)

VINTAGE <- "Conceptual; vocabulary from the Explorer and Draw the Fence (main f300635d); instruments from config/posture_policy_design.csv (main f300635d)"
SOURCE <- "Source: NEIS Center, Yards & Fences framework. Instrument examples from the Opportunity & Security Indices policy design (config/posture_policy_design.csv)."
CAVEATS <- c(
  "Conceptual diagram: yard widths and fence heights are illustrative, not measured counts of technologies or a score.",
  "The usual fence heights shown (high / moderate / low) are OSI's current policy-design defaults, which tie fence height to the yard; the paper's refinement treats height as a separate choice, so OSI's rule is shown as a starting point, not a requirement.",
  "Instrument examples are abbreviations of OSI policy-design text (verified against the CSV); they illustrate each intensity level and are not a complete toolkit.",
  "Explorer places Accelerate at Deployment & Use in the medium yard (medium fence); this diagram follows the paper's three objectives and does not show that mapping.")

HA <- attr(fig01a_plot(ct, family = FAM, family_medium = FAM_MEDIUM), "height")
yf_render("fig01a_three_yards_metaphor", "fig01",
  function() fig01a_plot(ct, family = FAM, family_medium = FAM_MEDIUM), body_h = HA,
  title = "Three strategic objectives require different approaches to industrial policy",
  subtitle = "Small, medium and large yards answer different policy questions. The yard sets the objective; fence height, the intensity of intervention, is adjustable in every yard.",
  notes = c("Note: Conceptual framework. Yard widths are illustrative (narrowly defined, more expansive, the default for most mature technologies), not counts of technologies. Solid fences show OSI's usual height for each yard; dashed lines show the same fence set higher or lower."),
  source = SOURCE, data = fig01_plotted(ct, "A"),
  meta = list(version = "A", headline = "Three strategic objectives require different approaches to industrial policy",
              caption = "The three yards of clean energy industrial strategy. Each yard answers a different policy question with its own test of success. Fence height (the intensity of intervention) is drawn adjustable: it is set at the minimum effective level for the objective, gates admit trusted sourcing, technology transfer and investment, and affordability constrains all three.",
              finding = "Framework exhibit: yard placement (objective) and fence height (intensity) are separate choices; protection and promotion work together; affordability and reassessment apply in every yard.",
              caveats = CAVEATS, vintage = VINTAGE, status = "Publication-ready", placement = "Introduction (conceptual framework)"))

HB <- attr(fig01b_plot(ct, family = FAM, family_medium = FAM_MEDIUM), "height")
yf_render("fig01b_objectives_and_intensity", "fig01",
  function() fig01b_plot(ct, family = FAM, family_medium = FAM_MEDIUM), body_h = HB,
  title = "The yard sets the objective; the fence height sets how hard policy intervenes",
  subtitle = "Three strategic objectives, each with its own policy question and test of success, and a separate continuum of intervention intensity that applies to all of them.",
  notes = c("Note: Conceptual framework. Intensity levels follow OSI's fence levels (low, moderate, high); the instruments under each level are examples abbreviated from OSI's policy design, not a complete toolkit."),
  source = SOURCE, data = fig01_plotted(ct, "B"),
  meta = list(version = "B", headline = "The yard sets the objective; the fence height sets how hard policy intervenes",
              caption = "Yard placement identifies the strategic objective (security, competitiveness or deployment); fence height is a separate choice along a continuum of intervention intensity, set at the minimum effective level. Protection and promotion work together, selective gates admit trusted sourcing, technology transfer and investment, affordability constrains every yard, and both placement and height are reassessed over time.",
              finding = "Framework exhibit: separating the objective (yard) from the intensity (fence) is the paper's refinement; OSI's current policy design still ties fence height to the yard.",
              caveats = CAVEATS, vintage = VINTAGE, status = "Publication-ready", placement = "Introduction (conceptual framework); presentations and briefings"))

# ---- notes -----------------------------------------------------------------------------------------------------------
notes <- c(
  "# Figure 1: Three yards, variable fences", "",
  "## Charts", "",
  "- `fig01a_three_yards_metaphor` (version A). Headline: *Three strategic objectives require different approaches to industrial policy.* Three progressively larger yards in side elevation, each with its fence at OSI's usual height (high / moderate / low) and dashed alternative heights plus an adjustment arrow, a gate of matching openness (selective / open / wide open) and a build inside; gate labels under each yard; under each yard its policy question, test of success, usual fence and an example build; full-width bands for affordability, selective gates (trusted sourcing, technology transfer, investment) and change over time.",
  "  Caption: The three yards of clean energy industrial strategy. Each yard answers a different policy question with its own test of success. Fence height (the intensity of intervention) is drawn adjustable: it is set at the minimum effective level for the objective, gates admit trusted sourcing, technology transfer and investment, and affordability constrains all three.",
  paste0("  ", SOURCE),
  "- `fig01b_objectives_and_intensity` (version B). Headline: *The yard sets the objective; the fence height sets how hard policy intervenes.* (1) a three-row table of yard, objective, policy question and test of success; (2) a separate neutral-coloured continuum of intervention intensity (OSI fence levels low / moderate / high) with three example instruments per level and an affordability wedge; (3) three principles (protect and promote, selective gates, reassess over time).",
  "  Caption: Yard placement identifies the strategic objective (security, competitiveness or deployment); fence height is a separate choice along a continuum of intervention intensity, set at the minimum effective level. Protection and promotion work together, selective gates admit trusted sourcing, technology transfer and investment, affordability constrains every yard, and both placement and height are reassessed over time.",
  paste0("  ", SOURCE), "",
  "## Finding", "",
  "- Conceptual exhibit, no empirical finding. It sets up the paper's refinement: the yard (objective) and the fence (intensity) are separate choices, and the right fence is the minimum effective intervention.",
  "- Why it matters: every later exhibit uses the three yards in the same colours (orange = security, deep blue = competitiveness, teal = deployment) and reads policy intensity separately from yard placement (Figures 6 and 7 compare actual tariff intensity with yard placement).",
  "- Effect on the framework: **qualifies** OSI as built. OSI's policy design currently ties fence height to the yard by rule (`R/strategic_position/policy_design.R::ppd_read_check()` refuses a fence level that does not follow the yard: Secure high, Compete and Accelerate moderate, Watch low; docs/strategic_position.md section 7, decision_framework_report.md section 24). The paper's refinement (SPEC section 1) decouples them. Version A therefore draws OSI's defaults as the solid fence and the alternatives as dashed lines; version B keeps the continuum in neutral ink so it is not read as a fourth yard colour.",
  "- Strongest illustration in OSI's own text of scope vs height: `secure_control` is 'a narrow, high fence around firmware, communications and remote access, while the hardware stays in an open, competitive market' (config/posture_policy_design.csv, fence_posture). A small yard can carry a high fence around a very small scope.", "",
  "## Method", "",
  "- No measured data. Text from: the SPEC Figure 1 table (objective, policy question, test of success, verbatim); the Explorer / Draw the Fence vocabulary (yard names, 'narrowly defined / more expansive / default for most mature technologies' from the SPEC, gate and fence wording from dashboard/src/content/vocabulary.ts, dashboard/src/fence/components/kit.tsx and dashboard/src/fence/content/policy.ts); and 15 instrument abbreviations from `config/posture_policy_design.csv` (main f300635d), each checked to be an exact item of the named variant's fence, gate or build list (`fig01_check_sources()`; table in data/processed/fig01_instrument_check.csv).",
  "- Usual heights and gate openness in version A follow OSI's policy-design levels: Secure variants fence `high`, gate `selective`; Compete variants fence `moderate`, gate `open`; Watch (`deploy`) fence `low`, gate `wide_open`.",
  "- Intensity examples (version B): Low = `deploy` fence instruments (genuine trade remedies, forced-labour restrictions, safety standards); Moderate = `compete_catch_up` / `compete_preserve` (sunset tariffs or content rules, performance-based procurement, conditional investment screening); High = `secure_control` / `secure_input` (trusted-source requirements, export controls on process technology, phased adversary-source limits).",
  "- Yard widths: A 0.78 / 1.30 / 1.86 in, B 0.22 / 0.40 / 0.62 in. Chosen only to read narrow / wider / widest; not derived from any count. (For reference only, not plotted: docs/strategic_position.md reports, for the 2026-10-30 run (not the c1bbb369 vintage pinned for this report), 206 high, 2,446 medium and 6,585 low fence cells across all economies; the ordering agrees with the drawing but the ratios are not represented and should not be.)",
  "- The plotted-data CSV (figures/data/<id>.csv) is the diagram's text table: version, section, yard, field, text, source.", "",
  "## Caveats", "",
  paste0("- ", CAVEATS), "",
  "## Discrepancies", "",
  "- **Fence height follows the yard (OSI) vs separate choice (paper).** OSI's policy design enforces Secure = high, Compete/Accelerate = moderate, Watch = low (`ppd_read_check()`); the paper's refinement says height is the minimum effective intervention for the objective and analytically distinct from placement. Recorded, not resolved: if the paper's refinement stands, `ppd_read_check()` and the Explorer's `YARD_AND_FENCE` labels ('Small yard / High fence' ...) describe a default, not a rule.",
  "- **Accelerate in the medium yard.** The Explorer's medium yard includes 'Accelerate at Deployment & Use' (vocabulary.ts `YARD_CHOICES`), i.e. a deployment objective with a medium fence; the paper's table puts deployment in the large yard. The diagram follows the paper's three objectives.",
  "- **Wording.** The Draw the Fence large-yard question (dashboard/src/fence/components/kit.tsx; also decision gate 4 in AssessView.tsx) is 'Would insisting on domestic production cost more than the strategic benefit it creates?'; the SPEC/paper wording 'Is domestic production worth its additional cost?' is used. The small-yard question in Draw the Fence ('Could foreign control ... create acute harm that markets cannot remedy in time?') is broader than the SPEC's 'Can a foreign actor disrupt a critical function?' (it includes chokepoint inputs as well as control); the SPEC wording is used.", "",
  "## QC", "",
  sprintf("- Instrument check: %d of %d abbreviations matched an exact item of the named OSI variant (0 problems). Variant levels used: %s.",
          sum(!nzchar(inst$problem)), nrow(inst), paste(sprintf("%s (fence %s, gate %s)", inst$variant, inst$fence_level, inst$gate_level)[!duplicated(inst$variant)], collapse = "; ")),
  "- SPEC table text (objective, policy question, test of success) compared verbatim with SPEC section 5 Figure 1.",
  "- No numbers are plotted. Both PNGs per version inspected at 6.5 in on the white and navy grounds for clipping, overlap and the 7 pt minimum.", "",
  "## Status", "",
  "Publication-ready (both versions), subject to NEIS choosing A or B and to the editorial decision on whether OSI's 'fence follows the yard' defaults should be shown as the solid fence (version A) at all.", "",
  "## Placement", "",
  "Introduction. Version B is the cleaner choice for the report and for slides; version A works as the opening visual of a presentation where the small-yard/high-fence metaphor is familiar.", "",
  "## QC review", "",
  "Independent reviewer, 2026-12-09. Checked:",
  "- Instruments: own R one-off (not fig01_check_sources()) split each named variant's list in config/posture_policy_design.csv (md5 c5b52388...) and confirmed all 15 OSI texts are exact items, and every variant's fence_level/gate_level matches the check table (secure_* high/selective, compete_* moderate/open, deploy low/wide_open; deploy_accelerate is moderate/open, covered by the Accelerate discrepancy).",
  "- SPEC table: all 9 objective / policy question / test-of-success strings in both CSVs are verbatim in SPEC section 5. The scope labels (Narrowly defined / More expansive / The default for most mature technologies) are from the SPEC prose below the table, not the table: source label corrected.",
  "- The three 'usual fence' phrases in version A are paraphrases of OSI fence_posture text, not verbatim items; the source label previously listed one mixed set of variants for all three rows. Now a per-yard paraphrase attribution.",
  "- Definitions read from code: ppd_read_check() in R/strategic_position/policy_design.R does enforce secure high, compete and deploy_accelerate moderate, deploy low; YARD_AND_FENCE and YARD_CHOICES in dashboard/src/content/vocabulary.ts match the discrepancy text. The 'Would insisting...' question is in Draw the Fence kit.tsx, not vocabulary.ts: attribution corrected.",
  "- The fence-count reference (206 / 2,446 / 6,585) is from the 2026-10-30 run in docs/strategic_position.md, not the pinned c1bbb369 vintage: wording corrected (still not plotted).",
  "- Claims: no numbers plotted; headlines are framework statements (A uses the SPEC's proposed headline). The version B affordability wedge said cost 'rises with intensity' as a rule; softened to 'generally rise', since builds also cost money independent of fence height. Intensity scale is an ordinal three-level scale drawn on a continuum, as the SPEC asks; levels are labelled, no numeric axis. No yard widths derived from counts.",
  "- Visual: in version A the fence mid-rail sat almost on top of the dashed alternative height in the medium yard (and crossed the large yard's build); fences now have a single top rail so the dashed heights read cleanly. Small-caps labels (column headers, band labels, yard names in B) were 6.4-6.6 pt, below the 7 pt rule: raised to 7 pt. Added a closing full stop to the dashed-lines callout. White and navy PNGs re-inspected after the final run.",
  "- Files: png/svg/pdf on both grounds, figures/data and meta JSON, data/inputs_used/fig01.csv present after final run (without YF_SKIP_PDF)."
)
writeLines(notes, yf_path("notes", "fig01.md"), useBytes = TRUE)
message("Wrote notes/fig01.md")
