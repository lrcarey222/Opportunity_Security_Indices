// The small "Where in the US" card on the US Country profile: static text and a link to /countries/USA/places.
// It loads no data, so the profile's first view does not grow; the page itself is a lazy route chunk.

import { Link } from 'react-router';

export function PlacesTeaser() {
  return (
    <aside className="panel mb-6 flex flex-wrap items-center justify-between gap-3 border-l-2 border-l-signal px-4 py-3" aria-label="Where in the US">
      <div className="min-w-0">
        <div className="eyebrow mb-1">SUB-NATIONAL · NEW</div>
        <p className="text-sm text-paper-dim">
          <span className="font-medium text-paper">Where in the US:</span> which US regions host each battery, solar and grid supply-chain step today, which have plants coming, and which could host one, set against the US choice for that step.
        </p>
      </div>
      <Link className="btn btn-ghost btn-sm shrink-0" to="/countries/USA/places">
        Open the regions &rarr;
      </Link>
    </aside>
  );
}
