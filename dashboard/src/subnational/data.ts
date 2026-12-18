// The sub-national data loader (public/data/subnational/, subnational/scripts/export_explorer.py): the manifest
// is fetched with no-cache and checked; the places document and the state outlines (hashed names) are fetched
// once per page life, checked, and shared. A missing manifest is 'NO_DATA' (a build without the export); any
// failure is retryable. Same shape as the agreements loader (agreements/data.ts).

import { useCallback, useEffect, useState } from 'react';
import type { FeatureCollection } from 'geojson';
import {
  SUBNATIONAL_DATA_DIR, SUBNATIONAL_MANIFEST_FILE, SubnationalContractError, checkAizDrivers, checkDeployPlants, checkPlaces, checkStates, checkSubnationalManifest,
  type AizDriversDoc, type DeployPlantsDoc, type PlacesDoc, type SubnationalManifest,
} from './contract.ts';

export type SubnationalLoadCode = 'NO_DATA' | 'NEWER' | 'CONTRACT' | 'NETWORK';

export class SubnationalLoadError extends Error {
  readonly code: SubnationalLoadCode;
  constructor(code: SubnationalLoadCode, message: string) {
    super(message);
    this.name = 'SubnationalLoadError';
    this.code = code;
  }
}

/** Where the files come from: HTTP in the app, an in-memory fixture in tests. */
export interface SubnationalSource {
  manifest(): Promise<unknown>;
  json(file: string): Promise<unknown>;
}

type FetchLike = (url: string, init?: RequestInit) => Promise<Response>;

export function subnationalDataBase(): string {
  const base = (import.meta.env?.BASE_URL as string | undefined) ?? '/';
  return `${base.endsWith('/') ? base : `${base}/`}${SUBNATIONAL_DATA_DIR}`;
}

export function httpSubnationalSource(base = subnationalDataBase(), opts: { fetch?: FetchLike } = {}): SubnationalSource {
  const f: FetchLike = opts.fetch ?? ((u, i) => fetch(u, i));
  const get = async (file: string, init?: RequestInit): Promise<unknown> => {
    const what = `data/subnational/${file}`;
    const isManifest = file === SUBNATIONAL_MANIFEST_FILE;
    let res: Response;
    try {
      res = await f(`${base}${file}`, init);
    } catch (e) {
      throw new SubnationalLoadError('NETWORK', `${what} could not be fetched (${String((e as Error)?.message ?? e)}).`);
    }
    if (res.status === 404) throw new SubnationalLoadError(isManifest ? 'NO_DATA' : 'NETWORK', `${what} does not exist (HTTP 404).`);
    if (!res.ok) throw new SubnationalLoadError('NETWORK', `${what} could not be fetched (HTTP ${res.status}).`);
    const text = await res.text();
    try {
      return JSON.parse(text) as unknown;
    } catch {
      throw new SubnationalLoadError(isManifest ? 'NO_DATA' : 'CONTRACT', `${what} is not a JSON file.`);
    }
  };
  return { manifest: () => get(SUBNATIONAL_MANIFEST_FILE, { cache: 'no-cache' }), json: (file) => get(file) };
}

export interface SubnationalData {
  manifest: SubnationalManifest;
  places: PlacesDoc;
  states: FeatureCollection;
}

function asLoadError(e: unknown, what: string): SubnationalLoadError {
  if (e instanceof SubnationalLoadError) return e;
  if (e instanceof SubnationalContractError) {
    const newer = e.problems.some((p) => /needs a newer app/.test(p));
    return new SubnationalLoadError(newer ? 'NEWER' : 'CONTRACT', newer ? 'This data was exported for a newer version of the explorer; reload.' : `${what} does not match the contract (${e.problems.slice(0, 3).join('; ')}).`);
  }
  return new SubnationalLoadError('NETWORK', `${what} could not be loaded (${String((e as Error)?.message ?? e)}).`);
}

export async function loadSubnational(src: SubnationalSource): Promise<SubnationalData> {
  let manifest: SubnationalManifest;
  try {
    const m = await src.manifest();
    const pm = checkSubnationalManifest(m);
    if (pm.length) throw new SubnationalContractError('The sub-national manifest', pm);
    manifest = m as SubnationalManifest;
  } catch (e) {
    throw asLoadError(e, 'The sub-national manifest');
  }
  try {
    const [places, states] = await Promise.all([src.json(manifest.files.places), src.json(manifest.files.states)]);
    const pp = checkPlaces(places);
    if (pp.length) throw new SubnationalContractError('The places document', pp);
    const ps = checkStates(states);
    if (ps.length) throw new SubnationalContractError('The state outlines', ps);
    return { manifest, places: places as PlacesDoc, states: states as FeatureCollection };
  } catch (e) {
    throw asLoadError(e, 'The sub-national data');
  }
}

let shared: Promise<SubnationalData> | null = null;
let sharedSource: SubnationalSource | null = null;

/** Tests: use another source (and forget what was loaded). */
export function setSubnationalSource(src: SubnationalSource | null): void {
  sharedSource = src;
  shared = null;
  extras.clear();
}

function loadShared(): Promise<SubnationalData> {
  if (!shared) {
    shared = loadSubnational(sharedSource ?? httpSubnationalSource());
    shared.catch(() => {
      shared = null;
    });
  }
  return shared;
}

export interface SubnationalState {
  data: SubnationalData | null;
  error: SubnationalLoadError | null;
  retry: () => void;
}

export function useSubnational(): SubnationalState {
  const [data, setData] = useState<SubnationalData | null>(null);
  const [error, setError] = useState<SubnationalLoadError | null>(null);
  const [tick, setTick] = useState(0);
  useEffect(() => {
    let live = true;
    setError(null);
    loadShared().then(
      (d) => live && setData(d),
      (e) => live && setError(e instanceof SubnationalLoadError ? e : new SubnationalLoadError('NETWORK', String(e))),
    );
    return () => {
      live = false;
    };
  }, [tick]);
  const retry = useCallback(() => setTick((t) => t + 1), []);
  return { data, error, retry };
}

// ---- the optional files, loaded on demand (the high-voltage lines, the Deployment plants) ----------------

const extras = new Map<string, Promise<unknown>>();

function loadExtra<T>(file: string, check: (x: unknown) => string[], what: string): Promise<T> {
  let pr = extras.get(file);
  if (!pr) {
    pr = (sharedSource ?? httpSubnationalSource()).json(file).then((x) => {
      const probs = check(x);
      if (probs.length) throw new SubnationalContractError(what, probs);
      return x;
    });
    pr.catch(() => extras.delete(file));
    extras.set(file, pr);
  }
  return pr as Promise<T>;
}

/** An optional file of the bundle, fetched only while `enabled` (null until it arrives or when absent). */
function useExtra<T>(file: string | undefined, enabled: boolean, check: (x: unknown) => string[], what: string): T | null {
  const [v, setV] = useState<T | null>(null);
  useEffect(() => {
    if (!file || !enabled) return;
    let live = true;
    loadExtra<T>(file, check, what).then((x) => live && setV(x), () => live && setV(null));
    return () => {
      live = false;
    };
  }, [file, enabled, check, what]);
  return enabled ? v : null;
}

export const useHvLines = (m: SubnationalManifest, enabled: boolean) => useExtra<FeatureCollection>(m.files.hv_lines, enabled, checkStates, 'The high-voltage lines');
export const useDeployPlants = (m: SubnationalManifest, enabled: boolean) => useExtra<DeployPlantsDoc>(m.files.deploy_plants, enabled, checkDeployPlants, 'The Deployment plants');
export const useAizDrivers = (m: SubnationalManifest, enabled: boolean) => useExtra<AizDriversDoc>(m.files.aiz_drivers, enabled, checkAizDrivers, 'The AIZ rating drivers');
