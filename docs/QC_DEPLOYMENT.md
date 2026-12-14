# AIB Explorer expert review: deployment, storage and security

This document describes how the review pages are hosted, where reviewer submissions go, what must never
happen, and the backend options NEIS can choose from. No backend is hard-wired in code (the endpoint is a
build variable). **Owner decision, 2026-12-07: option (e), a Firebase Realtime Database whose rules allow
adding submissions and nothing else**; the step-by-step setup is [QC_FIREBASE.md](QC_FIREBASE.md). Option (b),
the Power Automate flow chosen earlier the same day, stays documented as a fallback
([QC_POWER_AUTOMATE.md](QC_POWER_AUTOMATE.md)). Related:
[QC_SYSTEM_DESIGN.md](QC_SYSTEM_DESIGN.md) section 7, [QC_ADMIN_GUIDE.md](QC_ADMIN_GUIDE.md) (collecting and
exporting submissions), [QC_REVIEWER_GUIDE.md](QC_REVIEWER_GUIDE.md).

---

## 1. Architecture as built

- **A static site with no backend.** The Explorer, including `/review` and `/review/admin`, is a static
  React app (`dashboard/`). Everything a reviewer does runs in their browser. The site serves only
  public material: Explorer bundles, the built review data in `dashboard/public/data/review/` (case
  snapshots built from public outputs, question text, method cards, framework scenarios, a robustness
  map, a QC summary and clearly synthetic demo submissions). No submission, reviewer name or comment is
  ever part of the site.
- **Hosting.** The public site is published by hand to GitHub Pages from main, through the separate
  repository `lrcarey222/aib-explorer` (the Pages copy). The repository also contains a Netlify
  configuration, `dashboard/netlify.toml`, with a strict Content-Security-Policy (CSP):
  `default-src 'self'; script-src 'self'; style-src 'self' 'unsafe-inline'; img-src 'self' data: blob:;
  font-src 'self'; connect-src 'self'; worker-src 'self'; frame-ancestors 'self' https://neiscenter.org
  https://*.neiscenter.org; base-uri 'self'; form-action 'none'`.
  - `connect-src 'self'` means the browser may only send requests to the site's own origin. A live
    endpoint on another origin is blocked until `connect-src` names it.
  - **GitHub Pages cannot set response headers**, so `netlify.toml` (CSP included) does not apply to the
    Pages copy, and `dashboard/index.html` has no CSP `<meta>` tag. As built, the Pages copy therefore runs
    **without** a CSP. If NEIS keeps Pages hosting for the review, decide whether to add a
    `<meta http-equiv="Content-Security-Policy">` to `index.html` (a meta CSP cannot carry
    `frame-ancestors`), or to host the review build on Netlify or another host that sets headers.
- **Reviewer state.** Profile, drafts and submissions are kept in the reviewer's browser
  (`localStorage`, keys prefixed `aibx-review:v1:`, with an in-memory fallback and a warning when storage
  is not durable). The profile never leaves the browser; each submission carries a random reviewer code,
  the reviewer's expertise tags and self-ratings, a digest of the profile, and the name only when given
  and not anonymous.
- **Admin.** `/review/admin` reads files the admin loads from disk, in the admin's browser. It never
  uploads anything. Adjudications are kept in that browser until downloaded.
- **Build identity.** `vite.config.ts` injects the app's git commit and build date
  (`VITE_APP_COMMIT`, `VITE_BUILD_DATE`; existing environment values win). Every submission records
  them with the data release.

## 2. The three storage modes

Chosen at build time (`dashboard/src/review/sink.ts`; flags read by `sinkMode()` and
`review/appInfo.ts`):

| Variable | Values | Effect |
|---|---|---|
| `VITE_REVIEW_SINK` | `local` (default; any unknown value), `packet`, `http` | Where a finished submission goes |
| `VITE_REVIEW_ENDPOINT` | an `https://` URL | The target in `http` mode: the receiving URL, or with `firebase` the bare database URL. Without a valid URL every send fails with "No review endpoint is configured for this build", and the submission stays in the browser. Set it in a git-ignored `dashboard/.env.production.local` or the shell (a signed trigger URL must never be committed; a Firebase database URL is not secret) |
| `VITE_REVIEW_HTTP_FORMAT` | `simple` (default; any unknown value), `json`, `firebase` | `http` mode only: the request shape. `simple` POSTs the JSON text as `text/plain;charset=UTF-8` (no CORS preflight); `json` POSTs `application/json` (the browser preflights it); `firebase` PUTs `{body, received_at}` to the record's own path in a Firebase Realtime Database ([QC_FIREBASE.md](QC_FIREBASE.md) section 1) |
| `VITE_REVIEW_UI` | `1` to switch on | Shows the review toolbar and the "Report an issue" buttons to **every** visitor. Unset, they show only in a browser holding a reviewer profile (`reviewUiEnabled()`); the public Explorer is otherwise unchanged |

- **`local`, "Demo"**: `LocalSink` stores the submission in the browser. Nothing is sent. The reviewer
  downloads all their answers as one packet from `/review` and sends it by hand.
- **`packet`**: `PacketSink` stores a copy and downloads a one-submission packet
  (`aib-review-R-XXXXXXXX-<time>.json`, schema `aib-review-packet`; the file name carries the
  pseudonymous code, never a name). On a case, the case review and its decision-use and threat answers
  come as one packet.
- **`http`, "Live"**: the submission is first stored locally and listed as pending, then sent to
  `VITE_REVIEW_ENDPOINT` (a POST of its JSON text, or with `firebase` a PUT of that text wrapped as a record) with `credentials: 'omit'`, `mode: 'cors'`, `cache: 'no-store'`,
  `referrerPolicy: 'no-referrer'` and a 15-second timeout. No cookies, no credentials, no third-party SDK,
  and neither the payload nor the endpoint URL is ever logged or shown. Any 2xx clears the pending mark. A
  refused, timed-out or failed POST (a network or CORS error included) leaves the local copy pending and
  says so; "Send them again" on `/review` re-sends every pending submission with the **same**
  `submission_id`, so the receiver must write idempotently by that id. There is no automatic retry, and
  the reviewer can still download a packet.

**Request format (`VITE_REVIEW_HTTP_FORMAT`).** By default (`simple`) the body is sent with
`Content-Type: text/plain;charset=UTF-8`: a CORS "simple request", which browsers send without a
preflight. The receiver parses the text as JSON. With `json` the body goes as `application/json`, which is
not a simple content type, so browsers first send a CORS **preflight** (`OPTIONS`) that the endpoint must
answer (allowing the Explorer's origin, `POST` and the `Content-Type` header). Either way the response must
carry `Access-Control-Allow-Origin` with the Explorer's origin, or the browser hides the reply and the app
reports the send as unconfirmed.

Example builds (from `dashboard/`): `VITE_REVIEW_SINK=packet npm run build`; for live mode, put
`VITE_REVIEW_SINK=http` and `VITE_REVIEW_ENDPOINT=<endpoint>` in the git-ignored
`dashboard/.env.production.local` and build as usual, plus the CSP change in section 5 where the host sets one
(exact commands for the Pages copy: [QC_FIREBASE.md](QC_FIREBASE.md) section 6). Every `VITE_*`
value is compiled into the public JavaScript: it is visible to anyone.

## 3. What must never happen

- **Submissions in a public repository.** Not in this repository, not in `lrcarey222/aib-explorer`, not
  in any Pages or artifact copy. `qc/private/` and `**/review_submissions/` are git-ignored here;
  `export-review.mjs` refuses to write anywhere in a work tree except an ignored `qc/private/`. Never
  point a backend at a git repository as its store.
- **Credentials in the frontend.** No API key, password, service token or connection string in a
  `VITE_*` variable or in source. The live endpoint must be a public, write-only URL whose service does
  its own validation, rate limiting and access control. (A Power Automate trigger URL is a special case:
  see 4b. A Firebase database URL is not a credential: its rules allow adding and nothing else, see 4e.)
- **Relying on the `/review` URL being secret.** It is not, and nothing depends on it: the review pages
  hold only public outputs and question text, and `/review/admin` holds nothing until an admin loads
  files on their own computer. Private data exist only in reviewers' browsers, in the packets they send
  and in NEIS's store.
- **Reading back submissions from the site.** No endpoint may let the browser list or read stored
  submissions. Retrieval is an admin task outside the site.

## 4. Backend options (option e chosen on 2026-12-07, replacing option b)

Each option is compatible with the code as built unless stated. In every case NEIS keeps the raw
submission JSON verbatim, brings it into `qc/private/submissions/` (one file per submission, or arrays,
or packets) and runs `export-review.mjs` ([QC_ADMIN_GUIDE.md](QC_ADMIN_GUIDE.md) section 10).

Common privacy points for every option:

- **Reviewer names.** A name travels only when the reviewer gives one and does not choose anonymity.
  Exports drop names unless `--include-names`. Decide whether names should be collected at all.
- **Consent and notice.** The app has no consent checkbox. Put a short notice (purpose, who at NEIS sees
  the answers, retention, contact, how to withdraw) in the campaign `description`, which is shown at the
  top of `/review`, and in the reviewer guide. NEIS to write the text.
- **Retention.** Decide how long raw submissions, packets, exports and any code-to-person key are kept,
  and where (RMI's Microsoft 365 tenant is the natural home). Reviewers can delete their own browser
  copy by clearing site data; there is no in-app delete.
- **Validation.** Any receiving service should accept only JSON with `schema: "aib-review-submission"`,
  `schema_version: 1`, a known `kind` and a bounded size (typical submissions are 1-7 kB; free-text caps allow about 200,000 characters, so the intake uses 262144), and reject
  everything else. The full validator is `validateSubmission` in `dashboard/src/review/manifest.ts`, and
  `export-review.mjs` re-validates on export in any case.

### (a) Packet mode plus email or SharePoint upload (zero infrastructure)

- **Build:** `VITE_REVIEW_SINK=packet`. No endpoint, no CSP change.
- **Flow:** each submit downloads a packet; reviewers email the files to a named NEIS mailbox or upload
  them to a SharePoint or OneDrive "file request" folder NEIS controls. The all-in-one download on
  `/review` is a safety net at the end.
- **Trade-offs:** nothing to run, secure or pay for; nothing reaches NEIS unless a reviewer sends it, so
  answers can be lost or arrive late; a handful of files per reviewer to collect by hand; duplicates are
  harmless (de-duplicated by `submission_id`).
- **Privacy:** data travel by email or upload inside RMI's tenant; set a mailbox or folder with
  restricted access; the files carry no name unless the reviewer gave one.
- **Admin retrieval:** save attachments or the upload folder's files into `qc/private/submissions/`.

### (b) Microsoft Power Automate HTTP-trigger flow to a SharePoint document library (chosen, then replaced by (e), 2026-12-07)

**The owner chose this option on 2026-12-07 and replaced it with option (e) the same day**; it stays built and
documented as a fallback. Full setup, test, build, export and privacy steps:
[QC_POWER_AUTOMATE.md](QC_POWER_AUTOMATE.md).

- **Build:** `VITE_REVIEW_SINK=http`, `VITE_REVIEW_ENDPOINT=<the flow's trigger URL>`,
  `VITE_REVIEW_HTTP_FORMAT=simple` (the default), in the git-ignored `dashboard/.env.production.local`, for
  the Pages build only. The Pages copy has no CSP, so nothing else changes there; the (legacy) Netlify copy
  would need the flow's origin in `connect-src` (section 5) in the same commit that switches it to `http`.
- **Flow:** "When an HTTP request is received" (who can trigger: Anyone; `POST`; no trigger schema, because
  the body arrives as `text/plain`), a size guard, Parse JSON with
  [`docs/review_intake/submission_schema.json`](review_intake/submission_schema.json), guards on schema,
  version, kind, the open campaign and the `submission_id` shape, then SharePoint **Create file** of the raw
  body as `<campaign_id>/<kind>/<submission_id>.json` in a library only NEIS can open, written idempotently
  (an existing file is kept and answered 202 again); respond 202 `{"received": true, "submission_id": ...}`,
  400 on a bad body, 500 when the write fails, every reply with `Access-Control-Allow-Origin` naming the
  Explorer's origin.
- **Trade-offs:** fits RMI's Microsoft 365; data stay in the tenant; no server code. But:
  - The trigger URL carries a signature in its query string: it is a **bearer secret** that is compiled
    into the public bundle, so anyone can find it and post to the flow (never read: the flow has no read
    path). The owner accepts this; the flow's guards, the size cap and the restricted library limit it,
    and `dashboard/src/review/secretGuard.test.ts` keeps the URL out of git.
  - **Rate limiting** is weak: flows have run and throughput limits, not per-client limits. The guards
    reject bad bodies early; watch the run history for unusual volume.
  - **Rotation** means a new trigger URL, a rebuild and a republish. Plan for it after the round, or at once
    if the URL is abused.
  - **CORS:** the app sends a simple request (no preflight), so the trigger does not need to answer
    `OPTIONS`; it must return `Access-Control-Allow-Origin` for the browser to read the reply. Both are to be
    confirmed with `scripts/review/send-test-submission.mjs` (QC_POWER_AUTOMATE.md sections 4 and 9).
  - The HTTP trigger is a premium connector: check licensing with RMI IT.
- **Privacy:** data in a SharePoint library in RMI's tenant, access by library permissions; the flow's run
  history (28 days) is limited to its owners, with secure inputs and outputs on; retention via a retention
  label.
- **Admin retrieval:** sync or download the campaign folder of the library into `qc/private/submissions/`
  (or anywhere outside a git work tree) and run `export-review.mjs --submissions <that folder>`.

### (c) A small serverless function (Azure Functions or Cloudflare Workers)

- **Build:** `VITE_REVIEW_SINK=http`, `VITE_REVIEW_ENDPOINT=https://<function URL>`; add its origin to
  `connect-src`.
- **Function:** accept `POST` (and the `OPTIONS` preflight) only from the Explorer's origin; validate the
  body (schema, kind, size); add a server-side receive time; write it to a private store (Azure Blob or
  Table storage in an RMI subscription; Cloudflare R2, KV or D1); return 202. No read endpoint. Rate-limit
  per IP; a challenge such as Turnstile would need code and CSP changes not built here.
- **Trade-offs:** the most control (validation, rate limits, logging without payloads, rotation without
  rebuild because the URL holds no secret) for a little code to write, deploy and maintain. Azure keeps
  data in RMI's tenant and region; Cloudflare needs a vendor and data-location review.
- **Privacy:** storage access limited to named NEIS staff; retention by a lifecycle rule; logs must not
  record bodies.
- **Admin retrieval:** download the stored objects (each is one submission JSON) into
  `qc/private/submissions/`.

### (d) A hosted database or form service with row-level security (for example Supabase)

- **Build:** `VITE_REVIEW_SINK=http` and an endpoint, plus `connect-src` for the service's origin.
- **Fit with the code as built:** the browser sends only `Content-Type`. A table insert through
  Supabase's REST API also needs an `apikey` header, so either put an Edge Function (or similar) in front
  of the table that accepts the plain POST, or add a header to `HttpSink` (a code change; the
  "anon" key is public by design, so this is not a secret, but it must be paired with RLS).
- **Security:** row-level security with an insert-only policy for anonymous users and no select, update
  or delete; a check constraint or function validating the JSON; rate limits from the service.
- **Trade-offs:** quick to set up, with a dashboard and SQL export; but a third-party processor outside
  RMI's tenant: needs a vendor and security review, a data-processing agreement and a decision on the
  data region (data residency). Free tiers can pause or change terms.
- **Admin retrieval:** export rows (SQL or CSV) and write each raw JSON value to a file in
  `qc/private/submissions/`.

### (e) Firebase Realtime Database with add-only rules (CHOSEN, 2026-12-07)

**The owner chose this option on 2026-12-07**, replacing (b). NEIS already runs Firebase Realtime Database for
the climate-week game and the 2028 primaries league. Full setup, rules, test, build, export and privacy steps:
[QC_FIREBASE.md](QC_FIREBASE.md).

- **Build:** `VITE_REVIEW_SINK=http`, `VITE_REVIEW_HTTP_FORMAT=firebase`, `VITE_REVIEW_ENDPOINT=<database URL>`
  in the git-ignored `dashboard/.env.production.local`. The Pages copy has no CSP; the Netlify copy would need the
  database origin in `connect-src` (section 5).
- **Fit with the code as built:** the browser PUTs `{body: <submission JSON text>, received_at: <server time>}`
  to `review/<campaign>/<kind>/<submission_id>` over the database's REST API. No SDK, no API key, no login.
- **Security:** security rules generated from the campaign config
  (`dashboard/scripts/review/build-firebase-rules.mjs` into `docs/review_intake/database.rules.json`, pasted into
  the console): no reads at all; a new record only for an active campaign inside its dates, under a well-formed
  id and known kind, with a body naming the same id, kind and campaign, under the size cap; no change or delete
  except an identical re-send. `dashboard/src/review/firebaseIntake.test.ts` evaluates the generated rules, and
  `send-test-submission.mjs --format firebase --check-rules` checks them live.
- **Trade-offs:** nothing secret in the public bundle; no licence (the free Spark plan is ample); campaign open and
  close is a rules change, not a rebuild. But data sit in Google's cloud under an RMI-owned Google account,
  outside the Microsoft 365 tenant (confirm with RMI IT or legal), and like (b) the rules cannot tell a reviewer
  from a stranger, so junk records are possible during an open campaign (delete them in the console).
- **Privacy:** only the project's owners can read, in the console; retention by deleting the campaign's node.
- **Admin retrieval:** the console's Export JSON, then `dashboard/scripts/review/fetch-firebase-submissions.mjs`
  writes one file per submission for `export-review.mjs`.

## 5. CSP edits for a live endpoint

For any `http` option, the site's CSP must allow the endpoint's origin, and only it:

```
connect-src 'self' https://<endpoint-origin>
```

- On Netlify: edit the `Content-Security-Policy` value in `dashboard/netlify.toml`. Leave
  `form-action 'none'` (the review uses `fetch`, not form posts) and every other directive as it is.
- On GitHub Pages: there is no header CSP (section 1). If NEIS adds a meta CSP to `index.html`, it must
  include the same `connect-src`.
- Change the CSP in the same commit as the build variables, and remove the origin when the endpoint is
  retired.

## 6. Local and demo use

- `npm run dev` (from `dashboard/`) serves the app with the default `local` sink: submissions stay in
  the browser; nothing is sent.
- `dashboard/public/data/review/fixtures/demo_submissions.json` holds **synthetic** submissions generated
  by `review/demo.ts` from a fixed seed (marked `synthetic: true` and `[synthetic]`). Load them in
  `/review/admin` with "Load the demo data (synthetic)": the page then warns that nothing shown is a real
  answer, and the CSV zip is named `-SYNTHETIC`. Never quote or count them as reviews.
- `build-review-data.mjs --no-demo` leaves the fixtures out (for example in a production build, if NEIS
  prefers).

## 7. Decision for round 1 (owner, 2026-12-07)

**Option (e), the Firebase intake**: `VITE_REVIEW_SINK=http`, `VITE_REVIEW_HTTP_FORMAT=firebase` and the database
URL, each submission written as one record that only the project's owners can read
([QC_FIREBASE.md](QC_FIREBASE.md)). It replaced option (b), the Power Automate intake, chosen earlier the same day:
Firebase puts nothing secret in the site, needs no premium licence, and NEIS has used it before. Option (b) stays
built and documented as a fallback (`VITE_REVIEW_HTTP_FORMAT=simple` with a trigger URL). Packet mode (option a)
stays the last resort: if a send fails, answers stay in the reviewer's browser, can be sent again, and can always
be downloaded as a packet. Open: RMI IT or legal to confirm that answers may be held in Google's cloud (QC_FIREBASE.md
section 9). (The earlier recommendation was packet mode, for zero infrastructure.)
