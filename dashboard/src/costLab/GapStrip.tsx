// One product's published gaps to China as dots on a shared scale (percent above China's cost), with the zones the
// reading uses. One hue: the dots differ by source, which the tooltip and the table below name.

import type { CostBundle, CostRow } from './data.ts';
import { gapText, valueText } from './data.ts';

export const DOMAIN: [number, number] = [-10, 200];
export const TICKS = [0, 50, 100, 150, 200];
export const pos = (x: number) => `${(100 * (Math.min(Math.max(x, DOMAIN[0]), DOMAIN[1]) - DOMAIN[0])) / (DOMAIN[1] - DOMAIN[0])}%`;
const width = (a: number, b: number) => `${(100 * (b - a)) / (DOMAIN[1] - DOMAIN[0])}%`;

/** The zones and gridlines behind a strip. */
function Ground({ bands }: { bands: CostBundle['bands'] }) {
  return (
    <>
      <span className="absolute inset-y-0" style={{ left: pos(bands.small_max), width: width(bands.small_max, bands.large_min), background: 'rgb(255 255 255 / 0.05)' }} />
      {TICKS.map((t) => (
        <span key={t} className="absolute inset-y-0 w-px" style={{ left: pos(t), background: t === 0 ? 'rgb(255 255 255 / 0.45)' : 'rgb(255 255 255 / 0.1)' }} />
      ))}
    </>
  );
}

export function StripAxis({ bands }: { bands: CostBundle['bands'] }) {
  return (
    <div aria-hidden="true">
      <div className="relative h-5 text-[0.6875rem] text-paper-mute">
        <span className="absolute -translate-x-1/2 whitespace-nowrap" style={{ left: pos((bands.small_max + bands.large_min) / 2) }}>Material</span>
        <span className="absolute whitespace-nowrap" style={{ left: pos(bands.large_min + 6) }}>Large</span>
      </div>
      <div className="relative h-5 text-[0.6875rem] tabular text-paper-mute">
        {TICKS.map((t) => (
          <span key={t} className={`absolute whitespace-nowrap ${t === 200 ? '-translate-x-full' : '-translate-x-1/2'}`} style={{ left: pos(t) }}>
            {t === 0 ? 'China' : `+${t}%`}
          </span>
        ))}
      </div>
    </div>
  );
}

export interface StripProps {
  rows: CostRow[];
  /** the table holds figures for this economy; when none of them counts, the strip says so */
  uncounted: boolean;
  bands: CostBundle['bands'];
  sourceLabel: (id: string) => string;
  /** the dot pointed at, followed by any others whose dots it covers */
  onShow: (el: Element, rows: CostRow[]) => void;
  onHide: () => void;
}

/** Width of a dot's button (w-6). Dots closer than this overlap, so the tooltip names them all. */
export const DOT_PX = 24;

export function GapStrip({ rows, uncounted, bands, sourceLabel, onShow, onHide }: StripProps) {
  const gaps = rows.map((r) => r.gap as number);
  const [lo, hi] = [Math.min(...gaps), Math.max(...gaps)];
  const show = (el: Element, r: CostRow) => {
    const w = el.parentElement?.clientWidth ?? 0;
    const reach = w > 0 ? (DOT_PX * (DOMAIN[1] - DOMAIN[0])) / w : 0;
    onShow(el, [r, ...rows.filter((x) => x !== r && Math.abs((x.gap as number) - (r.gap as number)) < reach)]);
  };
  return (
    <div className="relative h-9 w-full">
      <Ground bands={bands} />
      {rows.length === 0 ? (
        <span className="absolute inset-y-0 flex items-center text-xs text-paper-mute" style={{ left: pos(4) }}>{uncounted ? 'Figures found, none counted' : 'No published figure'}</span>
      ) : (
        <>
          <span className="absolute top-1/2 h-0.5 -translate-y-1/2 bg-ink-500" style={{ left: pos(lo), width: width(lo, hi) }} />
          {rows.map((r) => (
            <button
              key={r.id}
              type="button"
              className="absolute top-1/2 flex h-6 w-6 -translate-x-1/2 -translate-y-1/2 items-center justify-center"
              style={{ left: pos(r.gap as number) }}
              aria-label={`${sourceLabel(r.source)}, ${r.economy}: ${gapText(r.gap as number)} than China${r.value === undefined ? '' : `, ${valueText(r)}`}`.replace('about the same than', 'about the same as')}
              onPointerEnter={(e) => show(e.currentTarget, r)}
              onPointerLeave={onHide}
              onFocus={(e) => show(e.currentTarget, r)}
              onBlur={onHide}
            >
              <span className="block h-3 w-3 rounded-full" style={{ background: '#3fa5cd', boxShadow: '0 0 0 2px var(--color-ink-800)' }} />
            </button>
          ))}
        </>
      )}
    </div>
  );
}
