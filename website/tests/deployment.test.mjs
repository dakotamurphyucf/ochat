import test from 'node:test';
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import path from 'node:path';
import os from 'node:os';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { parse } from 'yaml';
import { createHash } from 'node:crypto';
import {
  deploymentHeaders,
  inspectCapacity,
  privateOutputFiles,
  limits,
} from '../scripts/deployment-policy.mjs';
import { inventory, verifyArtifact } from '../scripts/release-artifact.mjs';
import {
  checkApproval,
  requiredReviews,
} from '../scripts/release-approval.mjs';
import { checkQualification } from '../scripts/verify-production.mjs';
import redirectWorker from '../redirect/worker.mjs';
import { browserFixture } from './fixtures/browser-evidence.mjs';

test('named evidence uploads preserve attempt custody without masking upload failures', async () => {
  const workflow = parse(
    await fs.readFile(
      new URL('../../.github/workflows/website.yml', import.meta.url),
      'utf8',
    ),
  );
  const uploads = Object.entries(workflow.jobs).flatMap(([job, config]) =>
    config.steps
      .filter((step) => step.uses?.startsWith('actions/upload-artifact@'))
      .map((step) => ({ job, step })),
  );
  assert.ok(uploads.length > 0);
  // The Darwin bundle producer names both audit and handoff artifacts by
  // attempt. The other native uploads include the attempt in the workflow.
  const attemptScopedUploads = new Map([
    ['${{ steps.prepare.outputs.artifactName }}', 'darwin-prepare'],
    ['darwin-prepare-evidence-${{ github.run_attempt }}', 'darwin-prepare'],
    ['darwin-warm-evidence-${{ github.run_attempt }}', 'darwin-qualify'],
    [
      'desktop-native-${{ github.run_id }}-${{ github.run_attempt }}',
      'desktop-qualify',
    ],
    [
      'desktop-failure-receipts-${{ github.run_id }}-${{ github.run_attempt }}',
      'desktop-qualify',
    ],
  ]);
  const observedAttemptUploads = [];
  for (const { job, step } of uploads) {
    const { name, overwrite } = step.with;
    assert.ok(name, `${job}: evidence must have an explicit name`);
    if (attemptScopedUploads.has(name)) {
      assert.equal(job, attemptScopedUploads.get(name));
      assert.ok(
        overwrite === undefined || overwrite === false,
        `${job}/${name}: preserve evidence for this attempt`,
      );
      observedAttemptUploads.push(name);
    } else {
      assert.equal(
        overwrite,
        true,
        `${job}/${name}: reruns must replace evidence`,
      );
    }
    assert.ok(
      !step['continue-on-error'],
      `${job}: upload failures must remain failures`,
    );
  }
  assert.deepEqual(
    observedAttemptUploads.sort(),
    [...attemptScopedUploads.keys()].sort(),
  );
  for (const [job, name] of Object.entries({
    changes: 'ci-selection',
    semantics: 'website-semantic-evidence',
    framework:
      "${{ matrix.tier == 'normal' && format('framework-evidence-normal-{0}-x64', matrix.shard) || format('framework-evidence-{0}-{1}', matrix.tier, matrix.arch) }}",
    'deploy-production': 'production-deployment-evidence',
  })) {
    const found = uploads.filter(
      (upload) => upload.job === job && upload.step.with.name === name,
    );
    assert.equal(
      found.length,
      1,
      `${job}: preserve the existing evidence name`,
    );
    assert.equal(
      found[0].step.if,
      'always()',
      `${job}: retain failed-attempt diagnostics`,
    );
  }
});

test('public promotion honors the manual-review deferral and rejects incomplete hosted checks or stale evidence', () => {
  const artifact = {
    build: {
      environment: 'production',
      origin: 'https://docs.ochat.org',
      revision: 'a'.repeat(40),
      sha256: 'b'.repeat(64),
    },
  };
  const approval = {
    artifactSha256: artifact.build.sha256,
    origin: artifact.build.origin,
    revision: artifact.build.revision,
    reviews: Object.fromEntries(
      requiredReviews.map((name) => [
        name,
        {
          status: 'pass',
          reviewer: 'Test fixture',
          reviewedAt: '2026-09-07T00:00:00Z',
          evidence: 'Synthetic unit test only',
        },
      ]),
    ),
  };
  assert.equal(requiredReviews.includes('manualAccessibility'), false);
  assert.equal(checkApproval(artifact, approval).result, 'pass');
  approval.reviews.manualAccessibility = { status: 'deferred' };
  assert.equal(checkApproval(artifact, approval).result, 'pass');
  for (const name of requiredReviews) {
    const pending = structuredClone(approval);
    pending.reviews[name].status = 'pending';
    assert.equal(checkApproval(artifact, pending).result, 'blocked');
  }
  assert.equal(
    checkApproval(artifact, { ...approval, artifactSha256: 'c'.repeat(64) })
      .result,
    'blocked',
  );
  assert.equal(
    checkApproval(
      { build: { ...artifact.build, origin: 'https://release.ochat.test' } },
      { ...approval, origin: 'https://release.ochat.test' },
    ).result,
    'blocked',
  );
  assert.equal(
    checkApproval(
      { build: { ...artifact.build, environment: 'preview' } },
      approval,
    ).result,
    'blocked',
  );
});

test('workflow skips drafts, runs selected checks concurrently, and requires their results', async () => {
  const workflow = parse(
    await fs.readFile(
      new URL('../../.github/workflows/website.yml', import.meta.url),
      'utf8',
    ),
  );
  for (const trigger of Object.values(workflow.on))
    assert.ok(!trigger || (!trigger.paths && !trigger['paths-ignore']));
  assert.deepEqual(workflow.on.pull_request.types, [
    'opened',
    'synchronize',
    'reopened',
    'ready_for_review',
    'converted_to_draft',
  ]);
  assert.deepEqual(workflow.on.push.branches, ['main']);
  assert.equal(
    workflow.jobs.changes.if,
    "github.event_name != 'pull_request' || !github.event.pull_request.draft",
  );
  for (const name of ['semantics', 'website']) {
    assert.equal(workflow.jobs[name].needs, 'changes');
    assert.equal(
      workflow.jobs[name].if,
      `needs.changes.outputs.${name} == 'true'`,
    );
  }
  assert.equal(workflow.jobs['framework-plan'].needs, 'changes');
  assert.equal(
    workflow.jobs['framework-plan'].if,
    "needs.changes.outputs.framework == 'true'",
  );
  assert.deepEqual(workflow.jobs.framework.needs, [
    'changes',
    'framework-plan',
  ]);
  assert.equal(
    workflow.jobs.framework.if,
    "needs.changes.outputs.framework == 'true'",
  );
  assert.equal(workflow.jobs.framework.strategy['max-parallel'], 10);
  assert.equal(workflow.jobs.framework.strategy['fail-fast'], false);
  assert.deepEqual(workflow.jobs.website.strategy.matrix.environment, [
    'preview',
    'production',
  ]);
  assert.deepEqual(workflow.jobs.framework.strategy.matrix.include, [
    ...Array.from({ length: 8 }, (_, index) => ({
      tier: 'normal',
      shard: index + 1,
      arch: 'x64',
      runner: 'ubuntu-24.04',
    })),
    { tier: 'e2e', arch: 'x64', runner: 'ubuntu-24.04' },
    { tier: 'git-native', arch: 'arm64', runner: 'ubuntu-24.04-arm' },
  ]);
  assert.equal(workflow.jobs.framework['runs-on'], '${{ matrix.runner }}');
  const gate = workflow.jobs['release-gate'];
  assert.deepEqual(gate.needs, [
    'changes',
    'semantics',
    'framework-plan',
    'framework',
    'website',
    'browser',
    'website-qualification',
    'darwin-prepare',
    'darwin-qualify',
    'desktop-qualify',
  ]);
  assert.equal(
    gate.if,
    "always() && (github.event_name != 'pull_request' || !github.event.pull_request.draft)",
  );
  const run = gate.steps.find((step) => step.env?.NEEDS_JSON);
  assert.equal(run.env.NEEDS_JSON, '${{ toJSON(needs) }}');
  assert.equal(run.run, 'node .github/scripts/release-gate.mjs');
  const framework = workflow.jobs.framework;
  const nativeFixture = framework.steps.find(
    (step) => step.run === 'bash .github/scripts/provision-git-host.sh',
  );
  assert.ok(
    nativeFixture,
    'Normal and native groups require the pinned Git fixture',
  );
  assert.equal(nativeFixture.if, "matrix.tier != 'e2e'");
  const summaryUploads = framework.steps.filter(
    (step) =>
      step.uses === 'actions/upload-artifact@v4' &&
      step.with.name === 'framework-summary-normal-${{ matrix.shard }}-x64',
  );
  assert.equal(summaryUploads.length, 1);
  assert.equal(summaryUploads[0].if, "always() && matrix.tier == 'normal'");
  assert.equal(summaryUploads[0].with.path, '.ci-evidence/normal-shard.json');
  assert.equal(summaryUploads[0].with['if-no-files-found'], 'error');
  const summaryDownloads = gate.steps.filter(
    (step) =>
      step.uses === 'actions/download-artifact@v4' &&
      step.with.pattern === 'framework-summary-normal-*-x64',
  );
  assert.equal(summaryDownloads.length, 1);
  assert.equal(
    summaryDownloads[0].if,
    "needs.changes.outputs.framework == 'true'",
  );
  assert.equal(summaryDownloads[0].with.path, '.ci-evidence/normal-shards');
  assert.notEqual(summaryDownloads[0].with['merge-multiple'], true);
  assert.ok(
    !gate.steps.some(
      (step) => step.with?.pattern === 'framework-evidence-normal-*-x64',
    ),
  );
  const coverage = gate.steps.find(
    (step) => step.run === 'node .github/scripts/framework-qualification.mjs',
  );
  assert.ok(coverage, 'Gate must qualify all normal shard summaries');
  assert.equal(coverage.if, "needs.changes.outputs.framework == 'true'");
  assert.ok(
    workflow.jobs.changes.steps.some(
      (step) => step.run === 'node --test .github/tests/*.test.mjs',
    ),
  );
});

test('deployment capacity rejects excess rules, oversized assets and redirect loops', () => {
  assert.equal(
    inspectCapacity([{ bytes: 1 }], deploymentHeaders(false)).result,
    'pass',
  );
  assert.equal(
    inspectCapacity([{ bytes: limits.assetBytes + 1 }], '').result,
    'fail',
  );
  assert.equal(inspectCapacity([], '/' + 'x'.repeat(2000)).result, 'fail');
  assert.equal(
    inspectCapacity(
      [],
      Array.from({ length: 101 }, (_, i) => `/p${i}\n  X-Test: value`).join(
        '\n',
      ),
    ).result,
    'fail',
  );
  assert.equal(inspectCapacity([], '', '/a /b 301\n/b /a 301').result, 'fail');
  assert.equal(
    inspectCapacity([], '', '/a /b 301\n/b /c 301\n/c /d 301').result,
    'fail',
  );
  assert.equal(inspectCapacity([], '', '/old /docs/ 301').result, 'pass');
  assert.match(deploymentHeaders(false), /X-Robots-Tag: noindex/);
  assert.doesNotMatch(deploymentHeaders(true), /X-Robots-Tag/);
});

test('retained artifact verification rejects changed, additional and symlinked output', async () => {
  const directory = await fs.mkdtemp(
    path.join(os.tmpdir(), 'ochat-artifact-test-'),
  );
  try {
    await fs.mkdir(path.join(directory, 'dist'));
    await fs.writeFile(path.join(directory, 'dist/index.html'), 'known good');
    await fs.writeFile(path.join(directory, 'wrangler.jsonc'), '{}');
    await fs.mkdir(path.join(directory, 'redirect'));
    await fs.writeFile(
      path.join(directory, 'redirect/worker.mjs'),
      'original redirect',
    );
    const actual = await inventory(path.join(directory, 'dist'));
    const manifest = {
      build: { sha256: actual.sha256 },
      files: actual.files,
      configSha256: createHash('sha256').update('{}').digest('hex'),
      redirect: await inventory(path.join(directory, 'redirect')),
    };
    await fs.writeFile(
      path.join(directory, 'artifact.json'),
      JSON.stringify(manifest),
    );
    await verifyArtifact(directory);
    await fs.writeFile(path.join(directory, 'dist/index.html'), 'changed');
    await assert.rejects(verifyArtifact(directory), /differ/);
    await fs.writeFile(path.join(directory, 'dist/index.html'), 'known good');
    await fs.writeFile(path.join(directory, 'dist/extra.html'), 'unapproved');
    await assert.rejects(verifyArtifact(directory), /differ/);
    await fs.unlink(path.join(directory, 'dist/extra.html'));
    await fs.symlink('index.html', path.join(directory, 'dist/link.html'));
    await assert.rejects(verifyArtifact(directory), /symlink/);
    await fs.unlink(path.join(directory, 'dist/link.html'));
    await fs.writeFile(
      path.join(directory, 'redirect/worker.mjs'),
      'changed redirect',
    );
    await assert.rejects(verifyArtifact(directory), /redirect Worker changed/);
  } finally {
    await fs.rm(directory, { recursive: true, force: true });
  }
});

test('production publishing is main-only, serialized, gated, and uses the tested artifact', async () => {
  const workflow = parse(
    await fs.readFile(
      new URL('../../.github/workflows/website.yml', import.meta.url),
      'utf8',
    ),
  );
  const publish = workflow.jobs['deploy-production'];
  assert.deepEqual(publish.needs, ['changes', 'release-gate']);
  assert.equal(
    publish.if,
    "always() && github.ref == 'refs/heads/main' && needs.changes.outputs.deploy == 'true' && needs.release-gate.result == 'success'",
  );
  assert.equal(publish.environment.name, 'production');
  assert.equal(publish.concurrency['cancel-in-progress'], false);
  assert.equal(workflow.permissions.contents, 'read');
  assert.deepEqual(Object.keys(workflow.on).sort(), [
    'pull_request',
    'push',
    'schedule',
    'workflow_dispatch',
  ]);
  assert.deepEqual(workflow.on.workflow_dispatch.inputs.mode.options, [
    'validate',
    'redeploy',
    'cold',
  ]);
  assert.ok(
    publish.steps.some(
      (step) =>
        step.uses === 'actions/download-artifact@v4' &&
        step.with.name === 'website-production-release',
    ),
  );
  assert.ok(
    !publish.steps.some((step) => /npm run build/.test(step.run || '')),
  );
  const secrets = Object.values(workflow.jobs)
    .flatMap((job) => job.steps || [])
    .filter((step) =>
      JSON.stringify(step).includes('secrets.CLOUDFLARE_API_TOKEN'),
    );
  assert.equal(secrets.length, 1);
  assert.equal(secrets[0].name, 'Publish qualified release');
});

test('publisher permits only main pushes and explicit main recovery, before touching credentials or artifacts', () => {
  const script = fileURLToPath(
    new URL('../scripts/publish-production.mjs', import.meta.url),
  );
  for (const event of ['push', 'pull_request', 'schedule', 'workflow_dispatch'])
    for (const ref of ['refs/heads/main', 'refs/heads/feature'])
      for (const mode of ['', 'validate', 'redeploy', 'cold']) {
        const result = spawnSync(
          process.execPath,
          [script, 'unused', 'unused', 'unused'],
          {
            env: {
              ...process.env,
              GITHUB_EVENT_NAME: event,
              GITHUB_REF: ref,
              GITHUB_REPOSITORY: 'dakotamurphyucf/ochat',
              CI_DEPLOY_MODE: mode,
              CLOUDFLARE_API_TOKEN: '',
              GITHUB_TOKEN: '',
            },
          },
        );
        const allowed =
          ref === 'refs/heads/main' &&
          (event === 'push' ||
            (event === 'workflow_dispatch' && mode === 'redeploy'));
        assert.notEqual(result.status, 0);
        assert.match(
          result.stderr.toString(),
          allowed
            ? /Deployment credentials missing/
            : /requires an Ochat main push or explicit main redeploy/,
        );
      }
  const foreign = spawnSync(
    process.execPath,
    [script, 'unused', 'unused', 'unused'],
    {
      env: {
        ...process.env,
        GITHUB_EVENT_NAME: 'push',
        GITHUB_REF: 'refs/heads/main',
        GITHUB_REPOSITORY: 'someone/else',
        CLOUDFLARE_API_TOKEN: '',
        GITHUB_TOKEN: '',
      },
    },
  );
  assert.match(
    foreign.stderr.toString(),
    /requires an Ochat main push or explicit main redeploy/,
  );
});

test('production qualification rejects stale, preview, failed, or mismatched evidence', () => {
  const revision = 'a'.repeat(40);
  const build = {
    result: 'pass',
    environment: 'production',
    origin: 'https://ochatlabs.com',
    revision,
    sha256: 'b'.repeat(64),
  };
  const good = [
    { build },
    { result: 'pass', revision },
    { result: 'pass', environment: 'production', artifactSha256: build.sha256 },
    { result: 'pass', artifactSha256: build.sha256 },
    { result: 'pass' },
    browserFixture(build),
    revision,
  ];
  checkQualification(...good);
  for (const mutate of [
    (args) => {
      args[0].build.environment = 'preview';
    },
    (args) => {
      args[0].build.origin = 'https://release.ochat.test';
    },
    (args) => {
      args[0].build.revision = 'c'.repeat(40);
    },
    (args) => {
      args[1].result = 'fail';
    },
    (args) => {
      args[1].revision = 'c'.repeat(40);
    },
    (args) => {
      args[2].artifactSha256 = 'c'.repeat(64);
    },
    (args) => {
      args[3].result = 'fail';
    },
    (args) => {
      args[4].result = 'fail';
    },
    (args) => {
      args[5].failedTests = ['broken-test'];
    },
    (args) => {
      args[5].status = 'failed';
    },
    (args) => {
      args[5] = { status: 'passed', failedTests: [] };
    },
    (args) => {
      args[5].shards.pop();
    },
  ]) {
    const args = structuredClone(good);
    mutate(args);
    assert.throws(() => checkQualification(...args));
  }
});

test('www redirect preserves encoded paths and query strings and rejects unrelated hosts', () => {
  for (const scheme of ['http:', 'https:'])
    for (const route of [
      '/',
      '/docs/start/first-agent/?q=a%2Fb&x=two+words',
      '/downloads/a%20b.chatmd',
    ]) {
      const response = redirectWorker.fetch(
        new Request(`${scheme}//www.ochatlabs.com${route}`),
      );
      assert.equal(response.status, 308);
      assert.equal(
        response.headers.get('location'),
        `https://ochatlabs.com${route}`,
      );
    }
  assert.equal(
    redirectWorker.fetch(new Request('https://unrelated.example/')).status,
    404,
  );
});

test('browser shards consume a single build per environment and gate requires qualification', async () => {
  const workflow = parse(
    await fs.readFile(
      new URL('../../.github/workflows/website.yml', import.meta.url),
      'utf8',
    ),
  );
  const {
    website,
    browser,
    'website-qualification': qualification,
  } = workflow.jobs;
  assert.deepEqual(browser.needs, ['changes', 'website']);
  assert.deepEqual(browser.strategy.matrix, {
    environment: ['preview', 'production'],
    shard: [1, 2],
  });
  assert.equal(browser.strategy['fail-fast'], false);
  assert.deepEqual(qualification.needs, ['changes', 'website', 'browser']);
  assert.equal(
    qualification.if,
    "!cancelled() && needs.changes.outputs.website == 'true' && needs.website.result == 'success'",
  );
  for (const job of [browser, qualification]) {
    assert.ok(
      !job.steps.some((step) => /npm run (build|content)/.test(step.run || '')),
    );
    assert.ok(
      job.steps.some(
        (step) =>
          step.uses === 'actions/download-artifact@v4' &&
          step.with.name === 'website-build-${{ matrix.environment }}',
      ),
    );
  }
  assert.equal(
    website.steps.filter((step) => step.run === 'npm run build').length,
    1,
  );
  assert.ok(
    !website.steps.some(
      (step) => step.with?.name === 'website-production-release',
    ),
  );
  assert.ok(
    browser.steps.some(
      (step) =>
        step.run ===
        'node scripts/browser-ci.mjs run .release/candidate ${{ matrix.shard }}',
    ),
  );
  assert.ok(
    qualification.steps.some(
      (step) =>
        step.run === 'node scripts/browser-ci.mjs merge .release/candidate',
    ),
  );
  assert.ok(
    qualification.steps.some(
      (step) =>
        step.with?.name === 'website-production-release' &&
        step.if ===
          "matrix.environment == 'production' && needs.browser.result == 'success'",
    ),
  );
});

test('private output exclusion checks artifact components without rejecting host ancestors', () => {
  const root = path.join(os.tmpdir(), 'scratch', 'planning', 'site', 'dist');
  const publicFile = path.join(root, 'docs', 'index.html');
  assert.deepEqual(privateOutputFiles(root, [publicFile]), []);
  for (const component of ['scratch', 'node_modules', 'planning']) {
    const topLevel = path.join(root, component, 'private.html');
    const nested = path.join(root, 'assets', component, 'private.html');
    assert.deepEqual(privateOutputFiles(root, [publicFile, topLevel, nested]), [
      topLevel,
      nested,
    ]);
  }
  assert.deepEqual(
    privateOutputFiles(root, [path.join(root, 'scratchpad', 'index.html')]),
    [],
  );
});
