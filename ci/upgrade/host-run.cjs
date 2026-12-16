const assert = require('node:assert/strict');
const fs = require('node:fs/promises');
const path = require('node:path');
const { createRequire } = require('node:module');
const { setTimeout: delay } = require('node:timers/promises');
const consumer = process.env.CLAFER_UPGRADE_CONSUMER;
const stage = process.env.CLAFER_UPGRADE_STAGE;
const user = process.env.CLAFER_UPGRADE_USER_DATA;
const reports = process.env.CLAFER_UPGRADE_REPORTS;
const { downloadAndUnzipVSCode, runTests } = createRequire(path.join(consumer, 'package.json'))('@vscode/test-electron');

async function resolveVSCode() {
  const cached = path.join(reports, 'vscode-executable.txt');
  try {
    const executable = (await fs.readFile(cached, 'utf8')).trim();
    if (executable) {
      await fs.access(executable);
      return executable;
    }
  } catch {}
  for (let attempt = 1; ; attempt++) {
    try {
      const executable = await downloadAndUnzipVSCode({ version: '1.151.0' });
      await fs.writeFile(cached, executable + '\n', 'utf8');
      return executable;
    } catch (error) {
      if (attempt >= 3) throw error;
      console.error(`VS Code download attempt ${attempt} failed (${error.message}); retrying...`);
      await delay(2000 * attempt);
    }
  }
}

async function main() {
  assert.ok(['fresh', 'legacy', 'partial', 'migrated', 'restarted'].includes(stage));
  const vscodeExecutablePath = await resolveVSCode();
  try {
    await runTests({ vscodeExecutablePath, extensionDevelopmentPath: consumer,
      extensionTestsPath: path.join(__dirname, 'host-suite.cjs'), extensionTestsEnv: process.env,
      launchArgs: [process.env.CLAFER_UPGRADE_WORKSPACE, '--user-data-dir=' + user,
        '--extensions-dir=' + path.join(user, 'test extensions'), '--disable-extensions',
        '--disable-workspace-trust', '--skip-welcome', '--skip-release-notes', '--disable-gpu', '--no-sandbox'] });
  } finally {
    await fs.cp(path.join(user, 'logs'), path.join(reports, stage + '-editor-logs'), { recursive: true }).catch(() => {});
  }
}
main().catch(error => { console.error(error); process.exitCode = 1; });
