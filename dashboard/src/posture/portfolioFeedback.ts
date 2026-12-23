// What the Portfolio Allocation Model finds for a supply-chain step (scripts/neis_integration/04_feedback.R writes
// public/data/portfolio-feedback/): the types, the check, the loader and the hook behind the drawer's one collapsed
// section (BuildHereSection.tsx). Shown only: nothing here may feed a score, a choice or a count.
// The file is fetched when a drawer it covers first opens. A missing or malformed file gives no steps and no error,
// so the drawer stays as it was; __tests__/portfolioFeedback.test.tsx checks the shipped file, so a bad one fails there.

import { useEffect, useState } from 'react';
import { cellSlug, type SupplyStage } from '../lib/stages.ts';

export const FEEDBACK_SCHEMA = 'neis-pam-feedback-explorer/0.2.0';
/** The section says the figures are unreviewed: a file with another status needs new words first. */
export const FEEDBACK_STATUS = 'descriptive_unreviewed';

/** The files there are, by economy and technology. */
const FILES: Readonly<Record<string, string>> = { 'USA|Batteries': 'usa-batteries.json' };

/** One step of the chain. Shares are 0 to 1; a null was not measured, or no tool tested was strong enough. */
export interface FeedbackStep {
  id: string;
  label: string;
  /** the Explorer's cell ("batteries-refining") and the layer inside it ("bess-cathode") */
  cell: string;
  layer: string;
  unit: string;
  /** before US tariffs */
  market_price: number;
  /** the first new US plant, with no federal support */
  full_cost: number;
  gap_share: number;
  /** "keeps running", "stops" or "stands alone": counting measured cost declines only, then with the assumed ones */
  after_support: string;
  after_support_with_learning: string;
  /** chance, over PAM's price swings, that the price covers a first plant's running cost; measured cost declines only */
  chance_running: number;
  tool: string | null;
  /** present value for one plant, 2027 $ million */
  tool_cost_usd_m: number | null;
  tool_legal: string | null;
  /** last year support of this kind can be signed under today's law and money */
  last_signing_year: number | null;
  /** share of 2035 need kept in a one-year cutoff of Chinese supply with no new policy; _low: little allied graphite is usable;
      _once: allied precursor already inside allied cathode is not counted again */
  kept_in_cutoff: number | null;
  kept_in_cutoff_low: number | null;
  kept_in_cutoff_once: number | null;
}

export interface PortfolioFeedback {
  schema: typeof FEEDBACK_SCHEMA;
  release_id: string;
  status: typeof FEEDBACK_STATUS;
  iso3: string;
  steps: FeedbackStep[];
}

const TEXT = ['id', 'label', 'cell', 'layer', 'unit', 'after_support', 'after_support_with_learning'] as const;
const NUMBER = ['market_price', 'full_cost', 'gap_share', 'chance_running'] as const;
const NUMBER_OR_NULL = ['tool_cost_usd_m', 'last_signing_year', 'kept_in_cutoff', 'kept_in_cutoff_low', 'kept_in_cutoff_once'] as const;
const TEXT_OR_NULL = ['tool', 'tool_legal'] as const;
const isRecord = (x: unknown): x is Record<string, unknown> => typeof x === 'object' && x !== null && !Array.isArray(x);

/** The document as typed, or an error naming the first thing wrong. */
export function checkFeedback(x: unknown): PortfolioFeedback {
  if (!isRecord(x) || x.schema !== FEEDBACK_SCHEMA) throw new Error(`Not a ${FEEDBACK_SCHEMA} document.`);
  if (x.status !== FEEDBACK_STATUS) throw new Error(`Unknown status ${String(x.status)}.`);
  if (typeof x.release_id !== 'string' || typeof x.iso3 !== 'string' || !Array.isArray(x.steps)) throw new Error('release_id, iso3 or steps is missing.');
  for (const s of x.steps as unknown[]) {
    if (!isRecord(s)) throw new Error('A step is not an object.');
    const bad =
      TEXT.find((k) => typeof s[k] !== 'string') ??
      NUMBER.find((k) => !Number.isFinite(s[k])) ??
      NUMBER_OR_NULL.find((k) => s[k] !== null && !Number.isFinite(s[k])) ??
      TEXT_OR_NULL.find((k) => s[k] !== null && typeof s[k] !== 'string');
    if (bad) throw new Error(`Step ${String(s.id)}: ${bad} is missing or malformed.`);
  }
  return x as unknown as PortfolioFeedback;
}

const cache = new Map<string, Promise<PortfolioFeedback>>();
/** Tests: forget what was loaded. */
export const clearFeedbackCache = (): void => cache.clear();

/** One request a file for the life of the page; a failure can be tried again. */
function loadFeedback(file: string): Promise<PortfolioFeedback> {
  let p = cache.get(file);
  if (!p) {
    p = (async () => {
      const base = (import.meta.env?.BASE_URL as string | undefined) ?? '/';
      const res = await fetch(`${base.endsWith('/') ? base : `${base}/`}data/portfolio-feedback/${file}`, { cache: 'no-cache' });
      if (!res.ok) throw new Error(`${file} returned HTTP ${res.status}.`);
      return checkFeedback(await res.json());
    })();
    p.catch(() => cache.delete(file));
    cache.set(file, p);
  }
  return p;
}

/** The steps filed under one cell of an economy; empty while loading, without a file and when the file cannot be used. */
export function useFeedbackSteps(iso3: string, tech: string, stage: SupplyStage): FeedbackStep[] {
  const file = FILES[`${iso3}|${tech}`] ?? null;
  const [doc, setDoc] = useState<PortfolioFeedback | null>(null);
  useEffect(() => {
    if (!file) return;
    let alive = true;
    loadFeedback(file).then(
      (d) => alive && setDoc(d),
      () => undefined,
    );
    return () => {
      alive = false;
    };
  }, [file]);
  if (!file || doc?.iso3 !== iso3) return [];
  const cell = cellSlug(tech, stage);
  return doc.steps.filter((s) => s.cell === cell);
}

/** The marked layer's steps first, each group in the file's order (the order of the chain). */
export const layerFirst = (steps: FeedbackStep[], layer: string | null): FeedbackStep[] => [...steps.filter((s) => s.layer === layer), ...steps.filter((s) => s.layer !== layer)];
