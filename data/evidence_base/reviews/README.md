# Researcher review ledgers

One CSV per imported review workbook, written by `scripts/60_evidence_review_pack.R --import`. `scripts/50` applies them
in date order on top of the AI-extracted records; the study YAML files are never rewritten. Do not edit ledgers by hand;
import a corrected workbook instead (a later ledger supersedes an earlier decision on the same record).
