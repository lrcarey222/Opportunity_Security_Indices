// Secret guard (docs/QC_POWER_AUTOMATE.md, "Keep the URL out of git"; docs/QC_FIREBASE.md, "What is secret"): no signed
// Power Automate / Logic Apps trigger URL, and no Google credential an owner uses to read the Firebase database (a
// service-account key file, a private key block, an OAuth access token), may be committed. The trigger URL goes in a
// git-ignored dashboard/.env.production.local or the shell for the Pages build only; the Firebase database URL is not
// secret. Scans the repository's tracked text files, plus untracked files git does not ignore (about to be added),
// with `git grep` (binary files skipped; node_modules is never tracked). Skipped outside a git work tree.

import { execFileSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { describe, expect, it } from 'vitest';

/**
 * A signed trigger URL: an http(s) URL on a Logic Apps / Power Platform / Power Automate host whose query carries a
 * sig= value of real length. Also caught when the URL is escaped: JSON slashes (`https:\/\/`), HTML `&amp;sig=`,
 * JSON `&sig=` and a percent-encoded `sig%3D`. Placeholders such as `sig=<signature>` or `sig=***` do not match.
 * Written once as POSIX ERE for `git grep -E`; the JavaScript form only swaps `[:space:]` for `\s`, so the unit tests
 * below exercise the same pattern the scan uses.
 */
const SIGNED_TRIGGER_ERE =
  "https?:(\\\\?/){2}[^[:space:]\"'<>`]*(logic\\.azure\\.com|powerplatform\\.com|powerautomate)[^[:space:]\"'<>`]*([?&;]|u0026)sig(=|%3d)[A-Za-z0-9%_-]{20,}";
const SIGNED_TRIGGER_RE = new RegExp(SIGNED_TRIGGER_ERE.replaceAll('[:space:]', '\\s'), 'i');

const HERE = dirname(fileURLToPath(import.meta.url));
function repoRoot(): string | null {
  try {
    return execFileSync('git', ['rev-parse', '--show-toplevel'], { cwd: HERE, encoding: 'utf8', stdio: ['ignore', 'pipe', 'ignore'] }).trim() || null;
  } catch {
    return null;
  }
}
const ROOT = repoRoot();

/**
 * A Google credential: a PEM private-key block (service-account key files hold one), a service-account key file's
 * type line, or an OAuth access token (ya29. followed by a long value). Built from parts so this file never matches.
 */
const GOOGLE_CREDENTIAL_ERE = ['-----BEGIN ([A-Z]+ )?PRIV', 'ATE KEY-----', '|"type": *"service_', 'account"', '|ya', '29\\.[A-Za-z0-9_-]{20,}'].join('');
const GOOGLE_CREDENTIAL_RE = new RegExp(GOOGLE_CREDENTIAL_ERE);

/** Every "file:line" of the work tree whose text matches the pattern (tracked, plus untracked-but-not-ignored). */
function scan(root: string, ere: string = SIGNED_TRIGGER_ERE, caseless = true): string[] {
  try {
    const out = execFileSync('git', ['grep', '-I', '-n', ...(caseless ? ['-i'] : []), '-E', '--untracked', '-e', ere, '--', '.', ':(exclude)**/node_modules/**'], {
      cwd: root,
      encoding: 'utf8',
      maxBuffer: 64 * 1024 * 1024,
      stdio: ['ignore', 'pipe', 'pipe'],
    });
    // report the file and line only: never echo the URL itself
    return out
      .split('\n')
      .filter(Boolean)
      .map((l) => l.split(':').slice(0, 2).join(':'));
  } catch (e) {
    // git grep exits 1 when nothing matches
    if ((e as { status?: number }).status === 1) return [];
    throw e;
  }
}

// assembled from parts so this file holds no matching line itself
const fake = (host: string, sig: string) => `https://${host}/workflows/abc/triggers/manual/paths/invoke?api-version=1&sp=%2Frun&sv=1.0&${'sig'}=${sig}`;
const REAL_SIG = 'Zx9_aB3-cD4eF5gH6iJ7kL8mN9oP0qR1sT2uV3wX4';

describe('the signed-trigger pattern', () => {
  it('matches signed trigger URLs on the Logic Apps and Power Platform hosts', () => {
    expect(SIGNED_TRIGGER_RE.test(fake(['prod-12', 'westeurope', 'logic', 'azure', 'com:443'].join('.'), REAL_SIG))).toBe(true);
    expect(SIGNED_TRIGGER_RE.test(fake(['default0123abcd', 'ef', 'environment', 'api', 'powerplatform', 'com:443'].join('.'), REAL_SIG))).toBe(true);
    expect(SIGNED_TRIGGER_RE.test(`${fake(['x', 'powerplatform', 'com'].join('.'), REAL_SIG).replace('/workflows', '/powerautomate/automations/direct/workflows')}`)).toBe(true);
  });
  it('does not match placeholders, masked URLs or other hosts', () => {
    const host = ['prod-12', 'westeurope', 'logic', 'azure', 'com'].join('.');
    for (const s of [fake(host, '<signature>'), fake(host, '***'), fake(host, '...'), fake(['example', 'test'].join('.'), REAL_SIG), `https://${host}/workflows/x?api-version=1`])
      expect(SIGNED_TRIGGER_RE.test(s), s).toBe(false);
    // a sig= value too short to be a real signature (they are about 43 characters)
    expect(SIGNED_TRIGGER_RE.test(fake(host, REAL_SIG.slice(0, 19)))).toBe(false);
  });
  it('matches the URL when it is escaped: JSON slashes, HTML &amp;, JSON \\u0026 and a percent-encoded sig%3D', () => {
    for (const s of escapedForms()) expect(SIGNED_TRIGGER_RE.test(s), s.slice(0, 40)).toBe(true);
  });
});

/** The signed URL as it may sit in a JSON, HTML or percent-encoded text (assembled, so no line here matches). */
function escapedForms(): string[] {
  const host = ['prod-12', 'westeurope', 'logic', 'azure', 'com:443'].join('.');
  const plain = fake(host, REAL_SIG);
  const bs = String.fromCharCode(92);
  return [
    plain,
    plain.replaceAll('/', `${bs}/`),
    plain.replace(`&${'sig'}=`, `&amp;${'sig'}=`),
    plain.replace(`&${'sig'}=`, `${bs}u0026${'sig'}=`),
    plain.replace(`&${'sig'}=`, `&${'sig'}%3D`),
  ];
}

describe('the pattern under git grep -E (the engine the scan uses)', () => {
  it.skipIf(!ROOT)('finds the same lines as the JavaScript form, in a temporary file outside the repository', () => {
    const dir = mkdtempSync(join(tmpdir(), 'aib-secret-guard-'));
    try {
      const host = ['prod-12', 'westeurope', 'logic', 'azure', 'com'].join('.');
      const lines = [...escapedForms(), fake(host, '<signature>'), fake(host, '***'), fake(host, REAL_SIG.slice(0, 19))];
      writeFileSync(join(dir, 'sample.txt'), `${lines.join('\n')}\n`);
      let out = '';
      try {
        out = execFileSync('git', ['grep', '--no-index', '-I', '-n', '-i', '-E', SIGNED_TRIGGER_ERE, '--', 'sample.txt'], { cwd: dir, encoding: 'utf8', stdio: ['ignore', 'pipe', 'pipe'] });
      } catch (e) {
        if ((e as { status?: number }).status !== 1) throw e;
      }
      const hit = out.split('\n').filter(Boolean).map((l) => Number(l.split(':')[1]));
      expect(hit).toEqual(lines.map((l, i) => (SIGNED_TRIGGER_RE.test(l) ? i + 1 : 0)).filter(Boolean));
      expect(hit).toEqual([1, 2, 3, 4, 5]);
    } finally {
      rmSync(dir, { recursive: true, force: true });
    }
  });
});

describe('repository scan', () => {
  it.skipIf(!ROOT)(
    'no tracked or about-to-be-added text file holds a signed trigger URL',
    () => {
      const hits = scan(ROOT as string);
      expect(hits, `signed trigger URL committed in: ${hits.join(', ')}. Move it to dashboard/.env.production.local (git-ignored) and rotate it (docs/QC_POWER_AUTOMATE.md).`).toEqual([]);
    },
    180_000,
  );
  it.skipIf(!ROOT)(
    'no tracked or about-to-be-added text file holds a Google private key, service-account key file or access token',
    () => {
      const hits = scan(ROOT as string, GOOGLE_CREDENTIAL_ERE, false);
      expect(hits, `Google credential committed in: ${hits.join(', ')}. Remove it, revoke it in the Google Cloud console, and keep keys outside the repository (docs/QC_FIREBASE.md).`).toEqual([]);
    },
    180_000,
  );
});

describe('the Google-credential pattern', () => {
  const bs = String.fromCharCode(92);
  const pem = ['-----BEGIN PRIV', 'ATE KEY-----'].join('');
  const typeLine = ['{ "type": "service_', 'account", "project_id": "x" }'].join('');
  const token = ['ya', '29.', 'a0AfB_byC1d2E3f4G5h6I7j8K9l0'].join('');
  it('matches key blocks, key files and access tokens (also inside JSON strings)', () => {
    for (const s of [pem, `"private_key": "${pem}${bs}nMIIE..."`, ['-----BEGIN RSA PRIV', 'ATE KEY-----'].join(''), typeLine, `access_token=${token}`])
      expect(GOOGLE_CREDENTIAL_RE.test(s), s.slice(0, 30)).toBe(true);
  });
  it('does not match public keys, placeholders or the Firebase database URL', () => {
    for (const s of ['-----BEGIN PUBLIC KEY-----', 'FIREBASE_ACCESS_TOKEN=<token>', 'ya29.<token>', 'ya29-not-a-real-token-0123456789abcdef', 'https://neis-review-default-rtdb.firebaseio.com'])
      expect(GOOGLE_CREDENTIAL_RE.test(s), s).toBe(false);
  });
});
