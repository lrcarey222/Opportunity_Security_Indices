// The US map of the "Where in the US" page: state outlines (Albers USA, Alaska and Hawaii inset) and one bubble
// per region for the selected stage. Established and Emerging regions are sized by capacity (or investment
// when the stage has no capacity), Ready regions are small rings, Partial regions faint dots; the rest are not
// drawn. Optional plant markers. Click a bubble to open the region; the selected region is ringed.

import { useMemo, useState } from 'react';
import { geoAlbersUsa, geoPath, scaleSqrt } from 'd3';
import type { FeatureCollection } from 'geojson';
import { INK } from '../theme/palette.ts';
import { useWidth } from '../charts/WorldMap.tsx';
import { LABEL_COLOR, bubbleValue, fmtCap, fmtCapex, type PlaceRow, type PlantRow } from './derive.ts';

export interface UsMapProps {
  states: FeatureCollection;
  /** transmission lines >= 230 kV (properties.kv), drawn under the bubbles when given */
  hvLines?: FeatureCollection | null;
  rows: PlaceRow[];
  plants: PlantRow[];
  showPlants: boolean;
  hasCapacity: boolean;
  capacityUnit: string | null;
  selected: number | null;
  onSelect: (r: number) => void;
}

const DRAWN = new Set(['Established', 'Emerging', 'Ready', 'Partial']);

export function UsMap({ states, hvLines, rows, plants, showPlants, hasCapacity, capacityUnit, selected, onSelect }: UsMapProps) {
  const [ref, width] = useWidth<HTMLDivElement>();
  const [hover, setHover] = useState<PlaceRow | null>(null);
  const w = Math.max(320, width || 900);
  const h = Math.round(w * 0.58);
  const proj = useMemo(() => geoAlbersUsa().fitSize([w, h], states), [w, h, states]);
  const path = useMemo(() => geoPath(proj), [proj]);
  const drawn = useMemo(() => rows.filter((r) => DRAWN.has(r.label) && r.lat !== null && r.lon !== null), [rows]);
  const rScale = useMemo(() => {
    const max = Math.max(1, ...drawn.filter((r) => r.labelCode <= 1).map((r) => bubbleValue(r, hasCapacity)));
    return scaleSqrt().domain([0, max]).range([3, Math.max(14, w / 40)]);
  }, [drawn, hasCapacity, w]);
  // draw the faint labels first, the plant-backed ones on top, largest first so small bubbles stay clickable
  const order = useMemo(
    () => [...drawn].sort((a, b) => b.labelCode - a.labelCode || bubbleValue(b, hasCapacity) - bubbleValue(a, hasCapacity)),
    [drawn, hasCapacity],
  );
  return (
    <div ref={ref} className="relative w-full">
      <svg width={w} height={h} role="img" aria-label="Map of US candidate regions coloured by place evidence for the selected stage">
        <g>
          {states.features.map((f, i) => (
            <path key={String(f.id ?? i)} d={path(f) ?? undefined} fill={INK[700]} fillOpacity={0.55} stroke={INK[500]} strokeWidth={0.6} />
          ))}
        </g>
        {hvLines && (
          <g aria-label="Transmission lines >= 230 kV" pointerEvents="none">
            {hvLines.features.map((f, i) => {
              const kv = Number((f.properties as { kv?: number } | null)?.kv ?? 0);
              return <path key={i} d={path(f) ?? undefined} fill="none" stroke={kv >= 500 ? '#fde68a' : kv >= 345 ? '#fbbf24' : '#a16207'} strokeOpacity={kv >= 345 ? 0.75 : 0.45} strokeWidth={kv >= 500 ? 1.4 : kv >= 345 ? 1 : 0.5} />;
            })}
          </g>
        )}
        <g>
          {order.map((r) => {
            const xy = proj([r.lon as number, r.lat as number]);
            if (!xy) return null;
            const plantBacked = r.labelCode <= 1;
            const rad = plantBacked ? rScale(bubbleValue(r, hasCapacity)) : r.label === 'Ready' ? 3.5 : 2;
            const col = LABEL_COLOR[r.label];
            const sel = selected === r.r;
            return (
              <circle
                key={r.r}
                cx={xy[0]}
                cy={xy[1]}
                r={rad}
                fill={r.label === 'Ready' ? 'none' : col}
                fillOpacity={r.label === 'Partial' ? 0.55 : 0.8}
                stroke={sel ? '#ffffff' : r.label === 'Ready' ? col : INK[900]}
                strokeWidth={sel ? 2 : r.label === 'Ready' ? 1.5 : 0.5}
                className="cursor-pointer"
                onClick={() => onSelect(r.r)}
                onMouseEnter={() => setHover(r)}
                onMouseLeave={() => setHover((x) => (x === r ? null : x))}
              >
                <title>{`${r.name}: ${r.label}`}</title>
              </circle>
            );
          })}
        </g>
        {showPlants && (
          <g aria-label="Plants">
            {plants.map((p, i) => {
              const xy = proj([p.lon, p.lat]);
              if (!xy) return null;
              if (p.mwOp !== null || p.mwPipe !== null) {
                // EIA-860M plants: circles sized by MW (operating filled, planned-only hollow)
                const mw = (p.mwOp ?? 0) || (p.mwPipe ?? 0);
                const rr = Math.max(0.8, Math.sqrt(mw) / 6);
                return (
                  <circle key={i} cx={xy[0]} cy={xy[1]} r={rr} fill={p.operating ? '#ffffff' : 'none'} fillOpacity={0.6} stroke="#ffffff" strokeWidth={0.4}>
                    <title>{`${p.name}${p.company ? ` (${p.company})` : ''}: ${p.mwOp ? `${Math.round(p.mwOp)} MW operating` : ''}${p.mwOp && p.mwPipe ? ', ' : ''}${p.mwPipe ? `${Math.round(p.mwPipe)} MW planned` : ''}`}</title>
                  </circle>
                );
              }
              return (
                <rect key={i} x={xy[0] - 2} y={xy[1] - 2} width={4} height={4} transform={`rotate(45 ${xy[0]} ${xy[1]})`} fill={p.operating ? '#ffffff' : 'none'} stroke="#ffffff" strokeWidth={0.8}>
                  <title>{`${p.name}${p.company ? ` (${p.company})` : ''}: ${p.status}${p.capex ? `, ${fmtCapex(p.capex)}` : ''}`}</title>
                </rect>
              );
            })}
          </g>
        )}
      </svg>
      {hover && (
        <div className="pointer-events-none absolute left-2 top-2 max-w-xs rounded border border-ink-600 bg-ink-900/95 px-3 py-2 text-xs text-paper-dim shadow-lg">
          <div className="font-medium text-paper">{hover.name}</div>
          <div>
            <span style={{ color: LABEL_COLOR[hover.label] }}>{hover.label}</span>
            {hover.score !== null && <> · evidence {hover.score}</>}
          </div>
          {(hover.plantsOp > 0 || hover.plantsPipe > 0) && (
            <div>
              {hover.plantsOp} operating, {hover.plantsPipe} pipeline · {fmtCapex(hover.capexOp + hover.capexPipe)}
            </div>
          )}
          {hasCapacity && (hover.capOp || hover.capPipe) ? (
            <div>
              Capacity {fmtCap(hover.capOp, capacityUnit)} operating, {fmtCap(hover.capPipe, capacityUnit)} pipeline
            </div>
          ) : null}
        </div>
      )}
    </div>
  );
}
