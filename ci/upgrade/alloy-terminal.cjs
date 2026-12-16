// Exercise the public command and real PTY. Saved witnesses prove the JVM ran;
// inspecting createTerminal arguments alone would not establish that.
const assert = require('node:assert/strict');
const fs = require('node:fs/promises');
const path = require('node:path');
const { setTimeout: delay } = require('node:timers/promises');
const vscode = require('vscode');

async function until(action, description) {
  const deadline = Date.now() + 45000;
  while (Date.now() < deadline) { const value = await action(); if (value) return value; await delay(100); }
  throw new Error('Timed out: ' + description);
}
async function read(file) { return fs.readFile(file, 'utf8').catch(error => { if (error.code === 'ENOENT') return ''; throw error; }); }

exports.verify = async function (workspace, bundle, mark) {
  const directory = path.join(workspace, 'models with spaces & symbols');
  await fs.mkdir(directory, { recursive: true });
  const closed = new Set();
  const subscription = vscode.window.onDidCloseTerminal(terminal => closed.add(terminal));
  const terminals = [];
  async function launch(file, previous) {
    const document = await vscode.workspace.openTextDocument(file);
    await vscode.window.showTextDocument(document);
    let opened;
    const listener = vscode.window.onDidOpenTerminal(terminal => { opened = terminal; });
    try {
      await vscode.commands.executeCommand('clafer.instancesAlloy');
      const terminal = await until(() => opened, 'Alloy terminal creation');
      terminals.push(terminal);
      const options = terminal.creationOptions;
      assert.match(options.shellPath, /(?:^|[\\/])java(?:\.exe)?$/i);
      assert.equal(options.cwd, directory);
      assert.deepEqual(options.shellArgs, ['--enable-native-access=ALL-UNNAMED', '-jar', path.join(bundle, 'clafersg.jar'),
        ...vscode.workspace.getConfiguration('clafer').get('claferIGArguments'),
        '--backend', 'alloy', '--repl', '--file', path.basename(file)]);
      assert.ok(await terminal.processId, 'Terminal did not start a process');
      if (previous) await until(() => closed.has(previous), 'previous Alloy terminal disposal');
      return terminal;
    } finally { listener.dispose(); }
  }
  async function save(terminal, file, expected) {
    const data = file + '.0.data', dot = file + '.1.dot', scope = file + '-scope';
    await Promise.all([data, dot, scope].map(p => fs.rm(p, { force: true })));
    terminal.sendText('saveScopes'); terminal.sendText('save'); terminal.sendText('dot');
    const witness = await until(async () => { const value = await read(data); return value.includes(expected) && value; }, 'saved Alloy witness');
    assert.match(await until(async () => { const value = await read(dot); return value.includes('digraph') && value.includes('}') && value; }, 'saved Alloy graph'), /digraph/);
    assert.ok(await until(async () => {
      const value = await read(scope);
      if (!value) return false;
      try { return Array.isArray(JSON.parse(value)); } catch { return false; }
    }, 'saved Alloy scopes'));
    return witness;
  }
  try {
    const file = path.join(directory, 'static & example.cfr');
    const customized = vscode.workspace.getConfiguration('clafer').get('claferIGArguments').includes('--scope');
    // Disable inferred scopes: this witness exists only if the retained --scope 2 reaches Alloy.
    await fs.writeFile(file, customized
      ? '//# OPTIONS --ss=none\nContainer *\n  item\n[ #Container = 2 ]\n'
      : 'Container\n  item\n');
    await fs.rm(file + '-scope', { force: true });
    const first = await launch(file);
    const witness = await save(first, file, 'Container');
    if (customized) assert.match(witness, /Container\$2/, 'Retained scope did not reach the solver');
    mark('real Alloy terminal solves static source and saves witness, graph and scopes');
    const replacement = await launch(file, first);
    await save(replacement, file, 'Container');
    replacement.sendText('q');
    await until(() => closed.has(replacement), 'replacement terminal exit');
    assert.equal(replacement.exitStatus?.code, 0);
    mark('rerunning the public Alloy command disposes the previous terminal and starts a working replacement');

    const temporal = path.join(directory, 'temporal & example.cfr');
    await fs.writeFile(temporal, 'A ?\n[ initially no A ]\n[ X some A ]\n');
    await fs.rm(temporal + '-scope', { force: true });
    const traceTerminal = await launch(temporal);
    const trace = await save(traceTerminal, temporal, 'State 1');
    assert.match(trace, /State 0/); assert.match(trace, /A/);
    traceTerminal.sendText('q');
    await until(() => closed.has(traceTerminal), 'temporal terminal exit');
    assert.equal(traceTerminal.exitStatus?.code, 0);
    mark('real Alloy terminal solves temporal source through the same command');
  } finally {
    for (const terminal of terminals) terminal.dispose();
    subscription.dispose();
  }
};
