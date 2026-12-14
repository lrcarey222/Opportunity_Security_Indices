// Chart of the Day: every generated day (public/data/chart-of-day/*.json) draws an SVG with its focus country
// visible, and the day-picking rules hide future drafts.

import { afterAll, afterEach, beforeAll, describe, expect, it } from 'vitest';
import { cleanup, render, waitFor } from '@testing-library/react';
import { readdirSync, readFileSync, existsSync } from 'node:fs';
import { join } from 'node:path';
import { ChartOfDayFigure } from './ChartOfDayFigure.tsx';
import { NewsHook } from './NewsHook.tsx';
import { fmtValue, pickDay, publishedDays, shortDate, type CodIndexDay, type CodSpec } from './data.ts';

const dir = join(__dirname, '..', '..', 'public', 'data', 'chart-of-day');
const files = existsSync(dir) ? readdirSync(dir).filter((f) => /^\d{4}-\d{2}-\d{2}\.json$/.test(f)) : [];

let restore: PropertyDescriptor | undefined;
beforeAll(() => {
  restore = Object.getOwnPropertyDescriptor(HTMLElement.prototype, 'clientWidth');
  Object.defineProperty(HTMLElement.prototype, 'clientWidth', { configurable: true, get: () => 720 });
});
afterEach(() => cleanup());
afterAll(() => {
  if (restore) Object.defineProperty(HTMLElement.prototype, 'clientWidth', restore);
});

describe('day picking', () => {
  const days = ['2026-11-19', '2026-11-18', '2026-11-17', '2026-11-16'].map((date) => ({ date, file: `${date}.json` }) as CodIndexDay);
  it('hides days after today and defaults to the latest published', () => {
    expect(publishedDays(days, '2026-11-17').map((d) => d.date)).toEqual(['2026-11-17', '2026-11-16']);
    expect(pickDay(days, '2026-11-17')?.date).toBe('2026-11-17');
    expect(pickDay(days, '2026-11-17', '2026-11-16')?.date).toBe('2026-11-16');
    expect(pickDay(days, '2026-11-17', '2026-11-19')).toBeNull();
  });
  it('formats values', () => {
    expect(fmtValue(2.13e9, 'usd')).toBe('$2.1bn');
    expect(fmtValue(4.5e8, 'usd')).toBe('$450m');
    expect(fmtValue(0.613, 'pct')).toBe('61%');
    expect(fmtValue(0.004, 'pct')).toBe('0.4%');
  });
});

describe('in the news', () => {
  const spec = {
    news: { headline: 'Japan announces support package for domestic rare-earth processing', publisher: 'Reuters', url: 'https://example.com/a',
            date: '2026-12-08', rank: 2, section: 'brief', event_id: 'e1', edition_date: '2026-12-09', score: 0.66 },
  } as unknown as CodSpec;
  it('shows the headline, publisher and date, linked to the publisher', () => {
    const { getByTestId } = render(<NewsHook spec={spec} />);
    const el = getByTestId('cod-news');
    expect(el.textContent).toContain('In the news');
    expect(el.textContent).toContain('Reuters, 8 Dec 2026');
    expect(el.querySelector('a')?.getAttribute('href')).toBe('https://example.com/a');
    expect(el.querySelector('a')?.getAttribute('rel')).toContain('noopener');
  });
  it('drops the link on the export card and for non-http links, and renders nothing without a story', () => {
    expect(render(<NewsHook spec={spec} plain />).getByTestId('cod-news').querySelector('a')).toBeNull();
    cleanup();
    const bad = { news: { ...spec.news!, url: 'javascript:alert(1)' } } as unknown as CodSpec;
    expect(render(<NewsHook spec={bad} />).getByTestId('cod-news').querySelector('a')).toBeNull();
    cleanup();
    expect(render(<NewsHook spec={{} as CodSpec} />).container.textContent).toBe('');
    expect(shortDate('2026-01-05')).toBe('5 Jan 2026');
  });
});

describe.skipIf(!files.length)('generated days render', () => {
  it.each(files)('%s', async (f) => {
    const spec = JSON.parse(readFileSync(join(dir, f), 'utf8')) as CodSpec;
    expect(spec.title.length).toBeGreaterThan(20);
    expect(spec.rows.length).toBeGreaterThan(1);
    if (spec.template !== 'leaderboard' && spec.template !== 'investment_trend') expect(spec.period, 'charts carry their data period').toBeTruthy();
    const { container } = render(<ChartOfDayFigure spec={spec} />);
    await waitFor(() => expect(container.querySelector('svg')).not.toBeNull());
    const text = container.textContent ?? '';
    // in charts that compare countries, the focus country is one of them (elsewhere it is named in the title)
    const compares = ['leaderboard', 'policy_leaders', 'investment_trend', 'ei_trend', 'export_share_trend', 'trade_map'];
    if (compares.includes(spec.template)) expect(text).toContain(spec.focus.name);
    expect(text).not.toContain('NaN');
    // a news-mode day carries only what a metadata-only source allows: headline, publisher, date, link
    if (spec.news) {
      expect(spec.news.headline.length).toBeGreaterThan(10);
      expect(spec.news.url).toMatch(/^https?:\/\//);
      expect(Object.keys(spec.news).sort()).toEqual(['date', 'edition_date', 'event_id', 'headline', 'publisher', 'rank', 'score', 'section', 'url']);
    }
  });
});
