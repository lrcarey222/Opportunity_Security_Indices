# AIB Explorer expert review: the Power Automate intake (setup guide for NEIS)

> **Replaced, 2026-12-07.** Later the same day the owner chose a Firebase Realtime Database instead:
> [QC_FIREBASE.md](QC_FIREBASE.md). This guide and the app's `simple` / `json` request formats are kept as a
> fallback; nothing below is needed for round 1 unless NEIS switches back.

**Owner decision, 2026-12-07 (since replaced).** Reviewer submissions go to a server: a Microsoft Power Automate flow ("When an
HTTP request is received", who can trigger: **Anyone**) that writes each submission as one JSON file into a
restricted SharePoint document library in RMI's tenant. The owner accepts the known trade-off that the flow's
trigger URL, which carries a signature (`sig=`) in its query string, is compiled into the public site: it lets
anyone **post** to the flow, never **read** anything. Everything below is there to keep that risk small.

This guide is for the person building the flow in Power Automate and the admin who builds the site and exports
the answers. Background: [QC_DEPLOYMENT.md](QC_DEPLOYMENT.md) (storage modes, what must never happen, option b,
CSP), [QC_ADMIN_GUIDE.md](QC_ADMIN_GUIDE.md) sections 9-10 (collecting and exporting).

Contents: 1 What the browser sends. 2 The library. 3 Build the flow. 4 Test it. 5 Build and publish the site.
6 Run the campaign (on, off, rotate). 7 Export. 8 Privacy. 9 What is assumed, not verified.

---

## 1. What the browser sends

`dashboard/src/review/sink.ts` (`HttpSink`, build variable `VITE_REVIEW_SINK=http`):

- One `POST` per submission to `VITE_REVIEW_ENDPOINT`, with `credentials: 'omit'` (no cookies), `mode: 'cors'`,
  `cache: 'no-store'`, `referrerPolicy: 'no-referrer'` and a 15-second timeout.
- **Body:** the submission JSON text, unchanged (`JSON.stringify(submission)`).
- **Content-Type:** `text/plain;charset=UTF-8` by default (`VITE_REVIEW_HTTP_FORMAT=simple`). That makes the POST
  a CORS "simple request": the browser sends it straight away, with **no `OPTIONS` preflight** (a Power Automate
  HTTP trigger is not known to answer preflights). `VITE_REVIEW_HTTP_FORMAT=json` sends `application/json`
  instead, for a backend that does answer preflights; do not use it with this flow.
- **Success** is any 2xx status. The flow answers **202**.
- The submission is saved in the reviewer's browser **before** it is sent and is listed as pending until a 2xx
  comes back. A refusal, a timeout, or a network or CORS failure leaves it pending and tells the reviewer
  plainly; "Send them again" on the review overview re-sends every pending submission **with the same
  `submission_id`**. The flow therefore writes idempotently by file name (section 3, step 6).
- The reviewer never sees the endpoint URL, its host or the service behind it, and the app logs nothing.

The envelope every submission has (`dashboard/src/review/model.ts` `Submission`):

| Field | Value |
|---|---|
| `schema` | `"aib-review-submission"` |
| `schema_version` | `1` |
| `submission_id` | `SUB-` + a random lower-case UUID (`newSubmission` in `dashboard/src/review/context.ts`), e.g. `SUB-0f8c2a4e-1b7d-4c3a-9e21-6d5f0a9b8c71` (40 characters). The test sender (section 4) uses `SUB-TEST-<uuid>` (45 characters) |
| `kind` | one of `case_review`, `method_feedback`, `framework_answer`, `decision_use`, `threat_review`, `data_issue`, `break_model`, `rapid_fire` |
| `campaign_id` | the campaign, e.g. `aib_qc_2027_round1` (null for an issue reported from an ordinary Explorer page outside a campaign: see the note in step 5) |
| `reviewer` | `{reviewer_id, name, anonymous, profile_digest, expertise}`: a random id, the name only if the reviewer gave one and is not anonymous |
| `created_at`, `submitted_at` | ISO times |
| `payload` | the answers; shape depends on `kind` |

The JSON schema for the flow's Parse JSON step is
[`docs/review_intake/submission_schema.json`](review_intake/submission_schema.json). It checks the envelope and
keeps `payload` loosely typed (`export-review.mjs` validates payloads fully on export).
`dashboard/src/review/intakeSchema.test.ts` keeps it in step with the app.

**Size.** The largest submission in the demo fixtures is about 6.3 kB (a rapid-fire round; a case review is
about 2 kB). The app caps free text (up to 30 notes of 4,000 characters on a case, other text fields at 8,000), so a
case review with every note filled could approach 200,000 characters. The flow refuses bodies over
**262144 characters** (256 Ki): ample headroom for real answers, small enough to stop someone posting large
files into the library.

## 2. The library

1. Pick the SharePoint site (owner to confirm which; a NEIS team site in RMI's tenant).
2. Create a document library named, for example, **AIB review submissions**.
3. Permissions: **Library settings > Permissions for this document library > Stop inheriting permissions**.
   Remove every group except a small NEIS group (and the flow owner's account, which the flow writes as). No
   "Anyone" or "People in RMI" sharing links. Do not add the library to a Team channel that has wider membership.
4. Optional: a retention label (section 8), versioning on (default).
5. Folders are created by the flow: `<campaign_id>/<kind>/` for real submissions and `_test/<campaign_id>/` for
   test submissions. If your tenant's Create file step does not create missing folders (section 9), create
   `aib_qc_2027_round1` with the eight kind folders and `_test/aib_qc_2027_round1` by hand first.

## 3. Build the flow

Create an **Instant cloud flow** with the trigger **When an HTTP request is received** (built-in Request
connector; premium: the flow owner needs a Power Automate Premium or per-flow licence, check with RMI IT). Use
the names below for the actions, so the expressions work as written (spaces become `_` in expressions).

### Step 1. Trigger: When an HTTP request is received

- **Who can trigger the flow:** Anyone.
- **Method:** `POST` (under advanced parameters). Leave **Relative path** empty.
- **Request Body JSON Schema: leave it empty.** The body arrives as `text/plain`, so the trigger must not try to
  validate it as JSON; the flow parses it itself in step 4.
- Optional, against floods: trigger **Settings > Concurrency control** on, degree of parallelism 5-10.
- Save the flow. The trigger then shows its **HTTP URL**. Copy it straight into the git-ignored build file
  (section 5). Never paste it into a ticket, chat, email, document or commit.

### Step 2. Variables (four Initialize variable actions)

| Name | Type | Value |
|---|---|---|
| `OpenCampaign` | String | `aib_qc_2027_round1` (the campaign that is open; change it for the next round) |
| `MaxBodyChars` | Integer | `262144` |
| `AllowedOrigins` | Array | `["https://lrcarey222.github.io"]`, plus `"https://<netlify or neiscenter host>"` only if that copy of the site also takes reviews |
| `ReplyOrigin` | String | expression below |

`ReplyOrigin` echoes the caller's origin when it is on the list, else the first allowed origin (a response may
name only one origin):

```
if(contains(variables('AllowedOrigins'), coalesce(triggerOutputs()?['headers']?['Origin'], '')), triggerOutputs()?['headers']?['Origin'], first(variables('AllowedOrigins')))
```

An origin is scheme and host only: the Pages site is `https://lrcarey222.github.io` (the `/aib-explorer/` path
is not part of it), with no trailing slash.

### Step 3. Compose `RawBody`, and the size guard

- **Compose**, named `RawBody`, input: `string(triggerBody())`.
- **Condition**, named `Size_ok`: `length(outputs('RawBody'))` *is less than or equal to*
  `variables('MaxBodyChars')`.
  - **False** branch: a **Response** named `Reply_400_size` (step 7) and nothing else.
  - **True** branch: steps 4 to 7.

### Step 4. Parse JSON (inside `Size_ok` True)

- **Parse JSON**, named `Parse_submission`.
  - **Content:** `json(outputs('RawBody'))`.
  - **Schema:** paste the whole of `docs/review_intake/submission_schema.json`.
- A body that is not JSON, or that breaks the schema, makes this action **fail**. Add a **Response**
  `Reply_400_parse` (step 7) and set its **Configure run after** to `Parse_submission` *has failed* only.

### Step 5. The guards (Condition `Envelope_ok`, run after `Parse_submission` *is successful*)

One condition in expression mode: choose **Edit in advanced mode** and enter the expression, or add a row
`@{<expression>}` *is equal to* `true`. Every part must hold:

```
and(
  equals(body('Parse_submission')?['schema'], 'aib-review-submission'),
  equals(body('Parse_submission')?['schema_version'], 1),
  contains(createArray('case_review','method_feedback','framework_answer','decision_use','threat_review','data_issue','break_model','rapid_fire'), body('Parse_submission')?['kind']),
  equals(body('Parse_submission')?['campaign_id'], variables('OpenCampaign')),
  or(
    and(startsWith(body('Parse_submission')?['submission_id'], 'SUB-TEST-'), equals(length(body('Parse_submission')?['submission_id']), 45)),
    and(not(startsWith(body('Parse_submission')?['submission_id'], 'SUB-TEST-')), startsWith(body('Parse_submission')?['submission_id'], 'SUB-'), equals(length(body('Parse_submission')?['submission_id']), 40))
  ),
  equals(length(split(body('Parse_submission')?['submission_id'], '-')), if(startsWith(body('Parse_submission')?['submission_id'], 'SUB-TEST-'), 7, 6)),
  not(contains(body('Parse_submission')?['submission_id'], '/')),
  not(contains(body('Parse_submission')?['submission_id'], '\')),
  not(contains(body('Parse_submission')?['submission_id'], '.')),
  not(contains(body('Parse_submission')?['submission_id'], ':')),
  not(contains(body('Parse_submission')?['submission_id'], ' '))
)
```

Why each guard:

- **schema and version** match: anything else is not from this app.
- **kind** is one of the eight: the folder name comes from it.
- **campaign_id equals `OpenCampaign`**: posts for an old, a future or no campaign are refused; the folder name
  comes from it.
- **submission_id has the app's shape** (`SUB-<uuid>`, or `SUB-TEST-<uuid>` for the test sender): the file name
  comes from it, so it must never carry a path character. Power Automate has no regular expressions, so the
  expression checks the prefix, the exact length, the number of dash-separated parts and the absence of `/`,
  `\`, `.`, `:` and spaces; the schema's `pattern` (`^SUB-(TEST-)?[0-9a-f]{8}-...$`) is the exact rule where
  Parse JSON enforces it (section 9).
- **size** was checked in step 3, before any parsing.

**False** branch: a **Response** `Reply_400_guard` (step 7).

> **Issues reported from ordinary Explorer pages.** The "Report an issue" buttons on Explorer pages (shown to a
> browser holding a reviewer profile) send `data_issue` / `break_model` submissions with `campaign_id: null`.
> The strict guard above refuses them (400); the reviewer is told and the report stays in their browser, to be
> downloaded and sent by hand. If NEIS wants them through the flow too, replace the campaign line with
> `or(equals(body('Parse_submission')?['campaign_id'], variables('OpenCampaign')), and(equals(body('Parse_submission')?['campaign_id'], null), contains(createArray('data_issue','break_model'), body('Parse_submission')?['kind'])))`
> and file them under `no_campaign/<kind>/` (in step 6 use `coalesce(body('Parse_submission')?['campaign_id'], 'no_campaign')`).

### Step 6. Write the file, idempotently (inside `Envelope_ok` True)

1. **Compose** `Folder`:
   ```
   if(startsWith(body('Parse_submission')?['submission_id'], 'SUB-TEST-'), concat('_test/', body('Parse_submission')?['campaign_id']), concat(body('Parse_submission')?['campaign_id'], '/', body('Parse_submission')?['kind']))
   ```
2. **Compose** `FileName`: `concat(body('Parse_submission')?['submission_id'], '.json')`
3. **SharePoint > Get file metadata using path**, named `Existing_file`: Site Address = the site; File Path =
   `/AIB review submissions/@{outputs('Folder')}/@{outputs('FileName')}`.
   - It **succeeds** when the file is already there (a re-send of the same submission) and **fails** (404) when it
     is not.
4. **SharePoint > Create file**, named `Create_submission_file`: Site Address = the site; Folder Path =
   `/AIB review submissions/@{outputs('Folder')}`; File Name = `@{outputs('FileName')}`; File Content =
   `@{outputs('RawBody')}` (the raw body, byte for byte what the browser sent).
   **Configure run after:** `Existing_file` *has failed* only. So the first copy of a submission is kept and is
   never overwritten.
5. Responses (step 7):
   - `Reply_202_created`, run after `Create_submission_file` *is successful*.
   - `Reply_202_duplicate`, run after `Existing_file` *is successful* (the file was already there: the browser
     re-sent after an unconfirmed send; answer 202 again so the reviewer's copy stops being pending).
   - `Reply_500`, run after `Create_submission_file` *has failed* or *has timed out* (for example a permissions
     problem). Never answer 2xx unless the file exists: the browser would stop re-sending.

Two identical posts at the same moment can both find no file; the second Create file then either fails
(`Reply_500`, and the browser re-sends later and gets `Reply_202_duplicate`) or writes the same bytes again.
Either way one file with the same content remains.

### Step 7. The Response actions

Every **Response** action (`Reply_202_*`, `Reply_400_*`, `Reply_500`) gets these **headers**:

| Header | Value |
|---|---|
| `Content-Type` | `application/json` |
| `Access-Control-Allow-Origin` | `@{variables('ReplyOrigin')}` |
| `Vary` | `Origin` |
| `Cache-Control` | `no-store` |

Status and body:

| Action | Status | Body |
|---|---|---|
| `Reply_202_created`, `Reply_202_duplicate` | `202` | `{"received": true, "submission_id": "@{body('Parse_submission')?['submission_id']}"}` |
| `Reply_400_size`, `Reply_400_parse`, `Reply_400_guard` | `400` | `{"received": false}` (never echo the input) |
| `Reply_500` | `500` | `{"received": false}` |

In each Response's settings leave **Asynchronous response** off: the browser waits up to 15 seconds for this reply.

**Why `Access-Control-Allow-Origin` is needed.** The site and the flow are on different origins, so the browser
applies CORS. A simple request is sent without asking first, and the flow runs whether or not the header comes
back; but the browser only lets the page **read** the reply when the response names the page's origin in
`Access-Control-Allow-Origin`. Without it, `fetch` fails as if the network were down: the file is written, yet the
reviewer is told sending could not be confirmed, the answer stays pending, and every "Send them again" posts it
once more (harmless, step 6, but confusing). The 400 replies carry the header too, so the reviewer sees "refused
(HTTP 400)" instead of a network error.

**Run history.** Power Automate keeps each run's inputs and outputs (the submission text) for 28 days, visible to
the flow's owners. Once testing is done, open **Settings** on the trigger, `RawBody`, `Parse_submission` and
`Create_submission_file` and turn on **Secure inputs** and **Secure outputs**, and keep the flow's owners to the
NEIS admins.

## 4. Test it

`dashboard/scripts/review/send-test-submission.mjs` posts **one clearly synthetic** submission the way the browser
does and prints the status, the response body and whether `Access-Control-Allow-Origin` came back. Its
`submission_id` starts `SUB-TEST-`, the reviewer code is `R-TEST`, it has no name, carries `"synthetic": true`, and
its text starts `[synthetic]`; the flow files it under `_test/<campaign_id>/`. The script never prints the full
URL (the `sig=` value is shown as `***`).

From `dashboard/`, with the URL in the git-ignored build file (section 5), so it never reaches the shell history:

```bash
node --env-file=.env.production.local scripts/review/send-test-submission.mjs
node --env-file=.env.production.local scripts/review/send-test-submission.mjs --dry-run                     # print, send nothing
node --env-file=.env.production.local scripts/review/send-test-submission.mjs --origin https://<other allowed origin>
```

Options: `--endpoint <url>` (otherwise `VITE_REVIEW_ENDPOINT` from the environment), `--format simple|json`
(default `simple`, as the site), `--campaign <id>` (default: the campaign in the built review data), `--origin`
(default `https://lrcarey222.github.io`, sent as the `Origin` header a browser adds), `--kind data_issue|break_model`,
`--twice` (send the same submission twice, to test idempotency).
Exit code 0 means a 2xx **and** a matching `Access-Control-Allow-Origin`.

Check, in order:

1. `status: 202`, body `{"received": true, "submission_id": "SUB-TEST-..."}`, `Access-Control-Allow-Origin:
   https://lrcarey222.github.io (matches the origin)`.
2. The file `_test/<campaign>/SUB-TEST-....json` exists in the library and its content is the JSON the script sent.
3. Re-send: run the script with `--twice`. Both sends answer 202; the second run ends in `Reply_202_duplicate`
   and the file is unchanged (its modified time is the first run's).
4. `--campaign some_other_campaign` gives `400`; an origin not on the list gives a 202 whose header does
   **not** match (the script says so).
5. In a browser: build the site with the endpoint (section 5), serve it locally with `npm run preview` only if
   its origin (`http://localhost:4173`) is temporarily on `AllowedOrigins`, or test on the published site with a
   throwaway reviewer profile; submit one report and confirm "Sent to NEIS." and a file under `<campaign>/<kind>/`.
   Delete test files afterwards (or leave `_test/` for the admins to empty).

If step 1 shows `400` for a body the script printed as valid, look at the failed run: if `RawBody` shows an
object with `$content-type` and `$content` instead of the JSON text, change `RawBody` to
`base64ToString(triggerBody()?['$content'])` (section 9).

## 5. Build and publish the site

The trigger URL is put in the build only through a **git-ignored** file or the shell, never in a committed file.
`dashboard/.gitignore` ignores `*.local`, which covers `.env.local` and `.env.production.local`. Use
**`dashboard/.env.production.local`**: Vite reads it for `npm run build` only, so `npm run dev` and the tests
stay in demo mode (a plain `.env.local` would switch them to live mode too).

`dashboard/.env.production.local` (three lines; the URL exactly as copied from the trigger, no quotes):

```
VITE_REVIEW_SINK=http
VITE_REVIEW_ENDPOINT=<the trigger's HTTP URL>
VITE_REVIEW_HTTP_FORMAT=simple
```

Then, from `dashboard/` in Git Bash:

```bash
git check-ignore -q .env.production.local && echo ignored    # must print "ignored"
MSYS_NO_PATHCONV=1 VITE_BASE=/aib-explorer/ npm run build
npm run budget
grep -lE 'logic\.azure\.com|powerplatform\.com' dist/assets/*.js >/dev/null && echo "endpoint compiled in"
git status --porcelain | grep -i "env" && echo "STOP: an env file is not ignored"
```

Then assemble and push the Pages copy as usual (`dashboard/README.md`, "Publishing"). Every `VITE_*` value is
compiled into the public JavaScript: that is the accepted trade-off. The Pages copy sets no Content-Security-Policy,
so no CSP change is needed there (QC_DEPLOYMENT.md section 5).

Instead of the file you can set the three variables in the shell for one build, reading the URL from a file kept
outside the repository so it is not typed into the history:

```bash
MSYS_NO_PATHCONV=1 VITE_BASE=/aib-explorer/ VITE_REVIEW_SINK=http VITE_REVIEW_HTTP_FORMAT=simple \
  VITE_REVIEW_ENDPOINT="$(cat "$HOME/aib-review-endpoint.txt")" npm run build
```

`.env.production.local` applies to **every** production build in that checkout (`npm run build`,
`npm run build:fence`, an artifact build with `VITE_ARTIFACT=1`): move it out of `dashboard/` after the Pages
build (or use the one-build shell form above), so the URL is not compiled into a copy that should not take reviews.

**The Netlify copy** (legacy, `dashboard/netlify.toml`) has `connect-src 'self'`, which blocks the POST. Only if
that copy takes reviews: in the **same commit** that switches its build to `VITE_REVIEW_SINK=http`, add the flow's
origin (scheme and host of the trigger URL, no path, no query, no signature) to `connect-src`, and add that site's
origin to `AllowedOrigins`. The endpoint itself goes in Netlify's environment variables, not in `netlify.toml`.

**The secret guard.** `dashboard/src/review/secretGuard.test.ts` (part of `npm test`) fails if any tracked text
file, or any untracked file git does not ignore, holds a signed Logic Apps / Power Platform trigger URL. If it
fires: remove the URL, and **rotate** it (section 6) even if the commit was never pushed.

## 6. Run the campaign: on, off, rotate

- **Before the campaign opens:** the flow can stay **off** (flow details > Turn off). A post to a flow that is off
  gets an error status; the reviewer's browser keeps the answer as pending.
- **Open:** set `OpenCampaign` to the campaign id, turn the flow **on**, set the campaign `status: active` in the
  site's review data, rebuild and publish (QC_ADMIN_GUIDE.md section 17).
- **During:** watch the run history (failed runs, unusual volume). Optional: a scheduled flow that emails NEIS a
  daily count of new files.
- **Close:** set the campaign `status: closed`, rebuild and publish, then turn the flow **off** (or change
  `OpenCampaign`) a few days later, so answers still pending in reviewers' browsers can arrive.
- **Rotate the URL** if it is abused or leaked, and after each round: in the designer, delete the trigger and add
  it again with the same settings (or **Save As** a copy of the flow and turn the old one off), so a new URL with
  a new signature is issued; the old URL stops working. Put the new URL in `.env.production.local`, rebuild,
  re-run the test sender, and republish. Answers pending in reviewers' browsers are re-sent to the new URL by the
  new build when they press "Send them again".

## 7. Export

1. Get the files onto your computer, **outside any git work tree** or inside the repository's git-ignored
   `qc/private/`: in the library, **Sync** (OneDrive) or select the campaign folder and **Download** (a zip), then
   unzip to, for example, `qc/private/submissions/aib_qc_2027_round1/`.
2. Point the exporter at the **campaign folder**, not the library root, so `_test/` is left out (or empty `_test/`
   first). If the flow also takes issues reported outside a campaign (the note in step 5), add the `no_campaign`
   folder as a second `--submissions` path. From `dashboard/`:

```bash
node scripts/review/export-review.mjs \
  --submissions ../qc/private/submissions/aib_qc_2027_round1 \
  --out ../qc/private/exports \
  --cases public/data/review/cases.aib_qc_2027_round1.json \
  --cards public/data/review/method_cards.json \
  --scenarios public/data/review/framework_scenarios.json \
  --rapid-fire public/data/review/rapid_fire.json \
  --adjudications ../qc/private/aib-review-adjudications.json
```

`--submissions` reads every `*.json` below the folder (one submission per file here). Invalid files are skipped
with a warning (`--strict` writes nothing instead); duplicates are de-duplicated by `submission_id`; names are left
out unless `--include-names`. The exporter refuses to write into a tracked or trackable directory. Packets that
reviewers download and email (when sending failed) can go into the same folder.

## 8. Privacy

- **Reviewer codes, not names.** Each submission carries a random reviewer id (exports show a pseudonymous
  `R-XXXXXXXX` code), expertise tags and self-ratings. A name travels only when the reviewer gives one and does not
  choose anonymity; exports drop names unless `--include-names`. Decide whether names are needed at all.
- **Who can read.** Only the NEIS group on the library (section 2) and the flow's owners (run history; secure
  inputs and outputs on, section 3). The trigger URL gives no read access to anything.
- **Notice and retention.** Put the privacy notice (purpose, who at NEIS sees the answers, retention, contact,
  withdrawal) in the campaign `description` and the reviewer guide. Apply a retention label to the library or
  delete the campaign folder at the end of the retention period.
- **Nothing goes in a git repository.** Not the trigger URL (secret guard, section 5), not submissions or exports
  (`qc/private/` and `**/review_submissions/` are git-ignored; the exporter refuses tracked folders), not the
  Pages repository except the built site itself.
- **What reviewers are told.** Live mode says: "Each answer is sent, when you submit it, to private RMI storage
  that only the NEIS team can open. Nothing is published." The site never names the service or shows the URL.

## 9. What is assumed, not verified

The flow could not be built or run while this guide was written. These Power Automate behaviours are assumptions;
the test in section 4 checks each one, and the fallback is given:

1. **A `text/plain` body arrives as a string** in `triggerBody()` when the trigger has no schema. Fallback: if the
   run shows `{"$content-type": ..., "$content": ...}`, use `base64ToString(triggerBody()?['$content'])` for
   `RawBody`.
2. **Custom response headers are returned as set**, including `Access-Control-Allow-Origin`, on a trigger that
   "Anyone" can call, and Power Automate does not add a conflicting CORS header of its own. Check with the test
   sender (it prints the header). If the header cannot be set, the browser cannot read replies: answers still
   arrive, but every send shows as unconfirmed and is re-sent on "Send them again". Then reconsider option (c) in
   QC_DEPLOYMENT.md.
3. **A simple `POST` is accepted without a preflight** and the trigger does not insist on `application/json`.
4. **Parse JSON enforces `enum`, `pattern` and `maxLength`** as well as `type` and `required`. The step 5 guards
   do not rely on it: they re-check everything that reaches a folder or file name.
5. **Get file metadata using path fails (404) for a missing file**, and **Create file creates missing folders**.
   If folders are not created, pre-create them (section 2). If Create file on an existing name overwrites rather
   than fails, the check-first design in step 6 still keeps the first copy.
6. **A flow that is off answers with an error status** (not a 2xx), so the browser keeps answers pending.
7. **The trigger URL format and host** (`*.logic.azure.com` for older flows, `*.environment.api.powerplatform.com`
   for newer ones) carry the signature in `sig=`. The secret guard and the test sender's masking cover both.
8. **Licensing**: the HTTP Request trigger is premium; confirm the flow owner's licence with RMI IT.
