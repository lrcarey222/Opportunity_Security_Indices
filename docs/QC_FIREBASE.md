# AIB Explorer expert review: the Firebase intake (setup guide for NEIS)

**Owner decision, 2026-12-07.** Reviewer submissions go to a **Firebase Realtime Database** owned by an
RMI-controlled Google account. This replaces the Power Automate flow chosen earlier the same day.
[QC_POWER_AUTOMATE.md](QC_POWER_AUTOMATE.md) stays as a fallback, and the app can still send to it. NEIS has run
Firebase Realtime Database before: the NEIS climate-week game (`NEIS/src/lib/net.ts`) and the 2028 primaries league
(`primaries-2028/scripts/40_firebase_rules.mjs`). Like the primaries league, this intake keeps its security rules
as a generated, tested file that you paste into the Firebase console.

Why Firebase and not Power Automate:

- **Nothing secret is compiled into the site.** The database URL is public by design; the rules decide what
  anyone can do. The Power Automate trigger URL carries a signature that works like a password.
- **No premium licence and no flow to build.**
- **Fewer unknowns.** The database answers browsers from other sites (CORS) itself. The rules are tested in this
  repository (`dashboard/src/review/firebaseIntake.test.ts` evaluates them) and live with the test sender.

This guide is for the person who sets up the database and the admin who builds the site and exports the answers.
Background: [QC_DEPLOYMENT.md](QC_DEPLOYMENT.md) (storage modes, what must never happen, CSP) and
[QC_ADMIN_GUIDE.md](QC_ADMIN_GUIDE.md) sections 9-10 (collecting and exporting).

Contents: 1 What the browser sends. 2 What is secret. 3 Create the database. 4 The rules. 5 Test it. 6 Build and
publish the site. 7 Run the campaign. 8 Export. 9 Privacy. 10 What is assumed, not verified.

---

## 1. What the browser sends

`dashboard/src/review/sink.ts` (`HttpSink`, build variables `VITE_REVIEW_SINK=http`, `VITE_REVIEW_HTTP_FORMAT=firebase`)
with the record logic in `dashboard/src/review/firebaseIntake.ts`:

- One `PUT` per submission to
  `<database URL>/review/<campaign_id>/<kind>/<submission_id>.json?print=silent`, with `credentials: 'omit'`,
  `mode: 'cors'`, `cache: 'no-store'`, `referrerPolicy: 'no-referrer'`, `Content-Type: application/json` and a
  15-second timeout. No Firebase library is added to the site; this is the database's REST API.
- **What is stored** at that path: `{"body": "<the submission's JSON text>", "received_at": <server time>}`. The
  body is the exact text the app built (`JSON.stringify(submission)`), kept as one string. The database would
  otherwise drop empty lists and nulls, and a resend could not be compared as a whole. `received_at` is set by the
  database's clock (`{".sv": "timestamp"}`), not the reviewer's.
- **Success** is any 2xx. With `print=silent` the database answers **204**. A refusal by the rules is **401**
  ("Permission denied").
- The submission is saved in the reviewer's browser **before** it is sent and stays on a pending list until a 2xx
  comes back. "Send them again" on the review overview re-sends it **byte for byte with the same
  `submission_id`**, and the rules accept an identical re-send (section 4), so a send whose reply was lost can be
  repeated safely.
- A submission with no campaign (Report a problem on an ordinary Explorer page) goes under `review/_none/`, and the
  rules refuse it unless `accept_no_campaign` is on (section 4).
- The reviewer never sees the URL or the name of the service, and the app logs nothing.

The envelope (schema, `SUB-<uuid>` ids, kinds, size) is the same as for the flow:
[`docs/review_intake/submission_schema.json`](review_intake/submission_schema.json) and QC_POWER_AUTOMATE.md
section 1. The largest accepted body is `max_body_chars` in `config/review/firebase.yml`: **262144** characters.

## 2. What is secret

| Item | Secret? | Where it lives |
|---|---|---|
| Database URL (`https://<project>-default-rtdb.firebaseio.com` or `https://<project>-default-rtdb.<region>.firebasedatabase.app`) | No: anyone may know it; the rules protect the data | `dashboard/.env.production.local` (git-ignored, for tidiness), compiled into the site |
| Security rules | No | `docs/review_intake/database.rules.json` (committed, generated) |
| The owners' Google logins | **Yes** | Never in the repository |
| A service-account key file, a database secret, an access token | **Yes** | Do not create one unless you need the REST export (section 8); keep it outside the repository |

The secret guard (`dashboard/src/review/secretGuard.test.ts`, part of `npm test`) fails if a tracked text file, or
an untracked file git does not ignore, holds a private key block, a service-account key file or a Google access
token. If it fires: remove the file and **revoke** the key or token in the Google Cloud console, even if the commit
was never pushed.

The site does **not** use the Firebase web config (`apiKey` and so on), Firebase Authentication or App Check.
Nothing about Firebase other than the database URL goes into the build.

## 3. Create the database

1. Sign in to <https://console.firebase.google.com> with the **RMI-controlled Google account** that will own the
   project (not a personal account). Add a second NEIS owner under Project settings > Users and permissions, so
   access does not depend on one person.
2. **Add project**, for example `neis-aib-review`. Google Analytics: off. Plan: **Spark** (free) is enough: 1 GB
   stored and 10 GB downloaded a month. A round of a few dozen reviewers stores a few MB.
3. **Build > Realtime Database > Create database.** Pick the location (United States, `us-central1`, unless RMI
   prefers Belgium, `europe-west1`; it cannot be changed later). Start in **locked mode** (all reads and writes
   refused).
4. Copy the database URL shown at the top of the Data tab. For `us-central1` it is
   `https://<project>-default-rtdb.firebaseio.com`; elsewhere
   `https://<project>-default-rtdb.<region>.firebasedatabase.app`. That is `VITE_REVIEW_ENDPOINT` (section 6).
5. Publish the rules (section 4).

Nothing else is needed: no web app registration, no Authentication, no Hosting.

## 4. The rules

The rules are **generated** from the campaigns (`config/review/campaigns/*.yml`: `status`, `opens`, `closes`) and
`config/review/firebase.yml`, by the pure function `buildFirebaseRules` in `dashboard/src/review/firebaseIntake.ts`.
From `dashboard/`:

```bash
node scripts/review/build-firebase-rules.mjs          # writes docs/review_intake/database.rules.json and says what each campaign accepts
node scripts/review/build-firebase-rules.mjs --check  # exit 1 if the committed file is stale
```

Then, in the console: **Realtime Database > Rules**, replace everything with the contents of
`docs/review_intake/database.rules.json`, and **Publish**. Do this after every change to a campaign's status or
dates or to `firebase.yml`. `firebaseIntake.test.ts` fails while the committed file is stale, but nothing can check
what is actually published in the console: re-run the test sender (section 5) after each publish.

What the rules allow:

| Request | Answer |
|---|---|
| Any read, anywhere (including by the site) | Refused |
| A write anywhere except a record path `review/<campaign>/<kind>/<id>` or `review_test/<campaign>/<kind>/<id>` | Refused |
| A new record under `review/` for an **active** campaign, inside its dates, with an id `SUB-<uuid>`, a known kind, and a body that names the same `submission_id`, `kind` and `campaign_id` and the `aib-review-submission` schema | Accepted |
| The same, for a **draft** or **closed** campaign, an unknown campaign, outside the dates, or with a `SUB-TEST-` id | Refused |
| The **identical** body again at an existing record (a re-send), or a write to `<id>/received_at` alone, while the campaign is open | Accepted: `received_at` moves to the server's time. So `received_at` is the time of the **latest** accepted write, and anyone who knows an id can refresh it while the campaign is open; nothing else about the record can change |
| A **different** body at an existing record, or a delete | Refused: a body can never be changed and a record never removed, except by the owners in the console |
| A record that is not exactly `{body, received_at}`, a priority on it, a body that is not a string starting `{`, a body over `max_body_chars`, or a `received_at` that is not the server's time | Refused |
| Under `review_test/`: a `SUB-TEST-<uuid>` id for any **draft or active** campaign, at any time, with the same checks | Accepted (for the test sender) |
| Under `review/_none/`, when `accept_no_campaign: true`: the kinds in `no_campaign_kinds`, with `"campaign_id":null` in the body | Accepted; refused while `accept_no_campaign: false` (the default) |

**Dates.** An active campaign accepts from the start of `opens` in the earliest time zone (UTC+14) to the end of
`closes` in the latest (UTC-12), so the dates hold wherever the reviewer is. With no `opens` or no `closes`, that
side is open. A draft campaign accepts nothing live, so the round cannot receive answers until NEIS opens it.

**The owners are not bound by the rules.** In the console they can read, export and delete anything.

## 5. Test it

`dashboard/scripts/review/send-test-submission.mjs --format firebase` sends **one clearly synthetic** submission the
way the browser does, but to `review_test/` (never `review/`). Its `submission_id` starts `SUB-TEST-`, the reviewer
code is `R-TEST`, it has no name, it carries `"synthetic": true`, and its text starts `[synthetic]`.

From `dashboard/`, with the build file of section 6 in place:

```bash
node --env-file=.env.production.local scripts/review/send-test-submission.mjs --twice --check-rules
```

(The format and URL come from `VITE_REVIEW_HTTP_FORMAT` and `VITE_REVIEW_ENDPOINT`; pass `--format firebase
--endpoint <database URL>` to override them.) Exit code 0 means every check passed. Expect:

1. Both sends: `status: 204 (success)`, and `Access-Control-Allow-Origin` present (`*` or the origin). The second
   send is the re-send: also 204.
2. `--check-rules`, five lines starting `ok`: a changed body under the same id is refused, the test id on the live
   node is refused, an unknown campaign is refused, and reading the record or the database is refused.
3. In the console, Data tab: `review_test/<campaign>/data_issue/SUB-TEST-...` holds `body` and `received_at`.
   Delete it (the bin icon on the record) when done.
4. In a browser: build the site (section 6), open the published site (or `npm run preview`), make a throwaway
   reviewer profile and submit a Report a problem from a review page. While the campaign is a **draft** the live
   node refuses it: the reviewer sees the send fail and the answer stays pending. That is correct. To see a
   success before the round opens, set the campaign `status: active` with today's dates on a scratch branch,
   regenerate and publish the rules, test, then publish the real rules again and delete the record.

## 6. Build and publish the site

`dashboard/.env.production.local` (git-ignored by `dashboard/.gitignore` `*.local`; read by `npm run build` only,
so `npm run dev` and the tests stay in demo mode):

```
VITE_REVIEW_SINK=http
VITE_REVIEW_HTTP_FORMAT=firebase
VITE_REVIEW_ENDPOINT=https://<project>-default-rtdb.firebaseio.com
```

Then, from `dashboard/` in Git Bash:

```bash
git check-ignore -q .env.production.local && echo ignored    # must print "ignored"
MSYS_NO_PATHCONV=1 VITE_BASE=/aib-explorer/ npm run build
npm run budget
grep -lE 'firebaseio\.com|firebasedatabase\.app' dist/assets/*.js >/dev/null && echo "database URL compiled in"
```

Then assemble and push the Pages copy as usual (`dashboard/README.md`, "Publishing"). The Pages copy sets no
Content-Security-Policy, so it needs no change. `.env.production.local` applies to every production build in that
checkout that uses `dashboard/vite.config.ts`, for example an artifact build (`npm run build:fence` has its own root,
`dashboard/fence/`, and does not read it): move it out of `dashboard/` after the Pages build so other copies do
not take reviews.

**The Netlify copy** (legacy, `dashboard/netlify.toml`) has `connect-src 'self'`, which blocks the request. Only if
that copy takes reviews: add the database origin (for example `https://neis-aib-review-default-rtdb.firebaseio.com`)
to `connect-src` in the **same commit** that switches its build to Firebase, and set the three variables in
Netlify's environment, not in `netlify.toml`.

## 7. Run the campaign

- **Before:** the campaign is `status: draft`; the rules accept only test records.
- **Open:** in `config/review/campaigns/<id>.yml` set `status: active` and the `opens`/`closes` dates. Rebuild the
  review data (QC_ADMIN_GUIDE.md section 17), run `build-firebase-rules.mjs`, **publish the rules in the console**,
  re-run the test sender, then build and publish the site. Commit the campaign file and the rules file together.
- **During:** the console's Realtime Database > Usage tab shows storage and traffic. The Data tab shows the records
  arriving (owners only).
- **Close:** set `closes` to a date a few days after the last day you announced, so answers still pending in
  reviewers' browsers can arrive. Then set `status: closed`, regenerate and publish the rules.
- **Stop at once** (abuse, a leak, a mistake): in the console Rules tab, replace everything with
  `{"rules": {".read": false, ".write": false}}` and Publish (the console's locked mode). Do **not** just add
  `".write": false` on `review`: in Realtime Database rules a parent's `false` cannot take back a permission a
  deeper rule grants, and the generated rules grant writes at the record level. Afterwards, publish the generated
  rules with the campaign `closed`, or re-open with the regenerated rules. Answers already stored are untouched;
  reviewers' new sends fail, stay pending in their browsers and go through after you re-open.
- **Junk records** (someone who knows the URL writes well-formed junk during an open campaign): the rules cannot tell
  a real reviewer from a stranger, because no login is involved, as with the flow. Delete junk in the console; the
  export (section 8) also drops anything that fails the app's validator. If it becomes a problem, Firebase App Check
  could be added later; it is not used now.

## 8. Export

Nobody can read the database except its owners, so the export starts in the console:

1. Console > Realtime Database > Data, on the `review` node (or the root), **⋮ > Export JSON**. Save the file
   **outside any git work tree** or in the repository's git-ignored `qc/private/`, for example
   `qc/private/firebase/aib-review-2027-01-31.json`.
2. From `dashboard/`, split it into one file per submission. Only consistent, valid records are written; the
   others are listed in `received.csv` and the exit code is 1. The test node is left out unless `--include-test`.
   Running it again into the same folder replaces the earlier split for the campaigns it covers: a
   `<campaign>/<kind>/SUB-*.json` file whose record is no longer in the database (junk or dry-run records you
   deleted) is removed. Other files in the folder, such as emailed packets, are left alone.

```bash
node scripts/review/fetch-firebase-submissions.mjs \
  --from ../qc/private/firebase/aib-review-2027-01-31.json \
  --out ../qc/private/submissions/aib_qc_2027_round1 \
  --campaign aib_qc_2027_round1
```

3. Export as usual (QC_POWER_AUTOMATE.md section 7 has the full command):

```bash
node scripts/review/export-review.mjs --submissions ../qc/private/submissions/aib_qc_2027_round1 --out ../qc/private/exports \
  --cases public/data/review/cases.aib_qc_2027_round1.json --cards public/data/review/method_cards.json \
  --scenarios public/data/review/framework_scenarios.json --rapid-fire public/data/review/rapid_fire.json
```

**Without the console** (optional): `--db <database URL>` reads the `review` node over REST with an owner's OAuth
access token in `FIREBASE_ACCESS_TOKEN`. The token is never typed on the command line and never printed. One way
to get it, with the Google Cloud CLI, signed in as an owner:

```bash
gcloud auth application-default login --scopes=https://www.googleapis.com/auth/firebase.database,https://www.googleapis.com/auth/userinfo.email,https://www.googleapis.com/auth/cloud-platform
FIREBASE_ACCESS_TOKEN="$(gcloud auth application-default print-access-token)" \
  node scripts/review/fetch-firebase-submissions.mjs --db https://<project>-default-rtdb.firebaseio.com --out ../qc/private/submissions/aib_qc_2027_round1
```

Tokens expire after an hour. If the read is refused, use the console export.

## 9. Privacy

- **Where the answers live.** In Google's cloud, in the region chosen in section 3, under the RMI-owned Google
  account. That is outside RMI's Microsoft 365 tenant. **Confirm with RMI IT or legal** that expert opinions and
  optional names may be held there before the round opens.
- **Who can read.** Only the project's owners and anyone they add, in the console. The site and the public cannot
  read anything (section 4). Keep the member list to NEIS.
- **Reviewer codes, not names.** As with every backend: a random reviewer id, a pseudonymous `R-XXXXXXXX` code in
  exports, a name only when the reviewer gives one and is not anonymous, and exports drop names unless
  `--include-names`.
- **Retention.** At the end of the retention period, delete the campaign's node in the console (and the exported
  JSON). Put the retention period in the privacy notice in the campaign `description` and the reviewer guide.
- **Nothing goes in a git repository**: not submissions, not exports (`qc/private/` is git-ignored and both scripts
  refuse tracked folders), not keys or tokens (secret guard).
- **What reviewers are told.** Live mode says: "Each answer is sent, when you submit it, to private RMI storage
  that only the NEIS team can open. Nothing is published." The site never names the service or shows the URL.

## 10. What is assumed, not verified

The database could not be created while this guide was written. The rules' logic is tested in this repository by
evaluating the generated expressions (`firebaseIntake.test.ts`), but these behaviours of the real service are
assumptions. The test sender (section 5) checks the first four:

1. **The rule functions behave as documented**: `contains`, `beginsWith` and `matches` (with `{n}` quantifiers) on
   strings, `hasChildren`, `now` equal to a `{".sv": "timestamp"}` value, and an expression error counting as a
   refusal. `--check-rules` exercises the refusals; the sends exercise the acceptances.
2. **The REST API answers a browser on another site**: the `OPTIONS` preflight for a `PUT` with
   `Content-Type: application/json`, and `Access-Control-Allow-Origin` on the reply. The test sender prints the
   header; the browser test in section 5 step 4 confirms it end to end.
3. **`print=silent` gives 204**, and a refusal gives 401 (the app treats any non-2xx as "not sent, kept pending").
4. **An identical re-send is accepted**, and its only effect is a new `received_at`. A record with a priority is
   refused (`newData.getPriority() === null`).
5. **The console's Export JSON** gives the tree as stored (`review` > campaign > kind > id > `{body, received_at}`).
   `fetch-firebase-submissions.mjs` also accepts an export of the `review` node alone.
6. **The OAuth token read** (`--db`) works with the scopes above. It is optional; the console export does not
   depend on it.
