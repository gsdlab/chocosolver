const assert = require('node:assert/strict');
const fs = require('node:fs/promises');
const path = require('node:path');
const { setTimeout: delay } = require('node:timers/promises');
const vscode = require('vscode');
const NATIVE = ['-m', 'alloy', '-m', 'clafer', '-m', 'html', '--self-contained'];
const VALID = '//# OPTIONS --import=library.cfr\n// résumé\nA : Base\n';
async function until(action, description) {
  const deadline = Date.now() + 45000;
  while (Date.now() < deadline) { const value = await action(); if (value) return value; await delay(100); }
  throw new Error('Timed out: ' + description);
}
async function replace(document, text) {
  const edit = new vscode.WorkspaceEdit();
  edit.replace(document.uri, new vscode.Range(document.positionAt(0), document.positionAt(document.getText().length)), text);
  assert.ok(await vscode.workspace.applyEdit(edit)); assert.ok(await document.save());
}
exports.run = async function () {
  const stage = process.env.CLAFER_UPGRADE_STAGE;
  const workspace = vscode.workspace.workspaceFolders[0].uri.fsPath;
  const report = { stage, status: 'failed', checks: [] };
  const mark = name => report.checks.push(name);
  try {
    const document = await vscode.workspace.openTextDocument(path.join(workspace, 'model.cfr'));
    await vscode.window.showTextDocument(document);
    await until(() => vscode.extensions.getExtension('gsdlab.clafer-syntax')?.isActive, 'extension activation');
    const config = vscode.workspace.getConfiguration('clafer');
    if (stage === 'fresh') {
      assert.deepEqual(config.get('claferIGArguments'), ['--diff', '--addtypes']);
      assert.equal(config.inspect('claferIGArguments').globalValue, undefined);
      assert.equal(config.inspect('claferIGArguments').workspaceValue, undefined);
      await require('./alloy-terminal.cjs').verify(workspace, process.env.CLAFER_UPGRADE_BUNDLE, mark);
      report.alloy_terminal_checks_passed = true;
      report.status = 'passed';
      return;
    }
    assert.deepEqual(config.inspect('claferIGArguments').globalValue, ['--addtypes', '--scope', '3']);
    assert.deepEqual(config.get('claferIGArguments'), ['--diff', '--scope', '2', '--bitwidth', '5', '--useuids']);
    assert.equal(config.get('clafersgBackend'), 'z3');
    assert.equal(vscode.workspace.getConfiguration('editor').get('fontSize'), 17);
    assert.equal(vscode.workspace.getConfiguration('editor').get('tabSize'), 3);
    assert.equal(vscode.workspace.getConfiguration('files').get('trimTrailingWhitespace'), false);
    assert.equal(vscode.workspace.getConfiguration('files').get('exclude')['**/historical-output'], true);
    assert.equal(config.get('compileOnSave'), false);
    assert.equal(config.get('languageServer'), false); // Preserve the user's existing preference.
    mark('unrelated user and workspace preferences preserved');
    if (stage === 'legacy') {
      assert.equal(config.get('compiler'), 'clafer');
      assert.equal(config.get('toolsPath'), process.env.CLAFER_UPGRADE_LEGACY);
      assert.deepEqual(config.inspect('arguments').globalValue, ['-m', 'choco']);
      assert.deepEqual(config.get('arguments'), ['-m', 'choco', '-m', 'html']);
      mark('extension activation preserves old settings for maintainer review');
    } else if (stage === 'partial') {
      assert.equal(config.get('compiler'), 'claferc');
      assert.equal(config.get('toolsPath'), process.env.CLAFER_UPGRADE_BUNDLE);
      assert.deepEqual(config.inspect('arguments').globalValue, NATIVE);
      assert.deepEqual(config.get('arguments'), ['-m', 'choco', '-m', 'html']);
      mark('old workspace override remains effective after updating user settings');
    } else {
      assert.equal(config.get('compiler'), 'claferc');
      assert.equal(config.get('toolsPath'), process.env.CLAFER_UPGRADE_BUNDLE);
      assert.deepEqual(config.get('arguments'), NATIVE);
      assert.deepEqual(config.inspect('arguments').globalValue, NATIVE);
      assert.deepEqual(config.inspect('arguments').workspaceValue, NATIVE);
      const oldAlloy = await fs.readFile(path.join(workspace, 'model.als'), 'utf8');
      await replace(document, 'A : MissingAfterUpgrade\n');
      await vscode.commands.executeCommand('clafer.compile');
      await until(() => vscode.languages.getDiagnostics(document.uri).some(d => d.message.includes('MissingAfterUpgrade')), 'native upgrade diagnostic');
      assert.equal(await fs.readFile(path.join(workspace, 'model.als'), 'utf8'), oldAlloy);
      mark('failed compilation reports a native error and preserves prior Alloy output');
      const added = stage === 'restarted' ? 'AfterRestart' : 'AfterUpgrade';
      await replace(document, VALID + added + ' ?\n');
      await vscode.commands.executeCommand('clafer.compile');
      for (const suffix of ['als', 'html', 'des.cfr']) {
        await until(() => fs.readFile(path.join(workspace, 'model.' + suffix), 'utf8').then(s => s.includes(added), () => false), 'fresh ' + suffix);
      }
      await until(() => vscode.languages.getDiagnostics(document.uri).length === 0, 'clear upgrade diagnostics');
      assert.equal(await fs.readFile(path.join(workspace, 'model.js'), 'utf8'), "Saved=Clafer('Saved').withCard(1,1);\n");
      mark('persisted settings select Java despite legacy tools earlier on PATH');
      if (stage === 'migrated') {
        const compiled = await fs.readFile(path.join(workspace, 'model.als'), 'utf8');
        assert.ok(compiled.includes('run show'), 'Plain compile must emit run show before testing --validate');
        await fs.unlink(path.join(workspace, 'model.als'));
        await vscode.commands.executeCommand('clafer.validate');
        const alloy = await until(() => fs.readFile(path.join(workspace, 'model.als'), 'utf8')
          .then(s => s.includes('pred show') && s, () => false), 'validated output');
        assert.ok(!alloy.includes('run show'));
        mark('validation uses the newly selected bundle');
      }
    }
    if (stage === 'migrated' || stage === 'restarted') {
      await require('./alloy-terminal.cjs').verify(workspace, process.env.CLAFER_UPGRADE_BUNDLE, mark);
      report.alloy_terminal_checks_passed = true;
    }
    report.status = 'passed';
  } catch (error) { report.error = String(error.stack || error); throw error; }
  finally {
    await fs.writeFile(path.join(process.env.CLAFER_UPGRADE_REPORTS, stage + '.json'), JSON.stringify(report, null, 2) + '\n');
    await vscode.commands.executeCommand('workbench.action.revertAndCloseActiveEditor');
  }
};
