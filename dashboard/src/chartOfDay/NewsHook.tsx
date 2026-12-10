// "In the news": the NEIS Brief story that a news-mode Chart of the Day was picked for (spec.news, written by
// R/chart_of_day/cod_news.R). Headline, publisher, date and a link to the publisher's page, nothing more: that is all
// a metadata-only (paywalled) source allows to be shown. `plain` drops the link (the PNG export card).

import type { CSSProperties } from 'react';
import { safeUrl, shortDate, type CodSpec } from './data.ts';

export function NewsHook({ spec, className = '', style, plain = false }: { spec: CodSpec; className?: string; style?: CSSProperties; plain?: boolean }) {
  const n = spec.news;
  if (!n || !n.headline) return null;
  const href = plain ? null : safeUrl(n.url);
  const meta = [n.publisher, n.date ? shortDate(n.date) : null].filter(Boolean).join(', ');
  return (
    <p className={`leading-snug text-paper-dim ${className}`} style={style} data-testid="cod-news">
      <span className="font-semibold uppercase tracking-wider" style={{ color: '#f58229', letterSpacing: '0.08em', marginRight: '0.6em' }}>
        In the news
      </span>
      {href ? (
        <a className="link text-paper" href={href} target="_blank" rel="noopener noreferrer">
          {n.headline}
        </a>
      ) : (
        <span className="text-paper">{n.headline}</span>
      )}
      {meta && <span className="text-paper-mute"> · {meta}</span>}
    </p>
  );
}
