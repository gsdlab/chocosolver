// Load the real consumer modules. Only their UI/server hosts are stubbed; compiler processes and files are real.
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const vm = require('node:vm');
const childProcess = require('node:child_process');
const { createRequire } = require('node:module');
const [sources, bundle, directory] = process.argv.slice(2).map(p => path.resolve(p));
fs.mkdirSync(directory, { recursive: true });
const children = new Set();
const invocations = [];
const launcher = path.join(bundle, process.platform === 'win32' ? 'claferc.cmd' : 'claferc');
const hasLauncher = fs.existsSync(launcher) && fs.statSync(launcher).isFile();
function spawnWith(expectLauncher) {
  return function spawn(file, args, options) {
    assert.equal(options?.shell, undefined);
    let commandLine = null;
    if (expectLauncher) {
      if (process.platform === 'win32') {
        assert.match(path.basename(file), /^cmd(?:\.exe)?$/i);
        assert.deepEqual(Array.from(args), ['/d', '/v:off', '/c', '%CLAFER_LAUNCHER_COMMAND%']);
        commandLine = options?.env?.CLAFER_LAUNCHER_COMMAND;
        assert.equal(typeof commandLine, 'string');
        assert.ok(commandLine.startsWith('"' + launcher + '" '), 'Unexpected launcher command: ' + commandLine);
      } else {
        assert.equal(path.resolve(file), launcher);
      }
    } else {
      assert.match(path.basename(file), /^java(?:\.exe)?$/i);
      assert.equal(args[0], '-jar');
      assert.equal(path.resolve(args[1]), path.join(bundle, 'claferc.jar'));
    }
    const child = childProcess.spawn(file, args, options);
    children.add(child);
    const invocation = { file, args: Array.from(args), commandLine, output: '', code: null };
    invocations.push(invocation);
    child.stdout.on('data', data => invocation.output += data);
    child.stderr.on('data', data => invocation.output += data);
    child.on('error', error => { throw error; });
    child.on('close', code => { invocation.code = code; children.delete(child); });
    return child;
  };
}
function bounded(run) {
  let timer;
  return Promise.race([run, new Promise((_, reject) => {
    timer = setTimeout(() => reject(new Error('Consumer compilation timed out')), 60000);
  })]).finally(() => clearTimeout(timer));
}
function model(name) {
  const work = path.join(directory, name + ' model');
  fs.mkdirSync(work);
  fs.writeFileSync(path.join(work, 'library.cfr'), 'abstract Base\n  child ?\n');
  fs.writeFileSync(path.join(work, 'model.cfr'), '//# OPTIONS --import=library.cfr\n// résumé\nA : Base\n[ some A.child ]\n');
  return work;
}

async function editor() {
  const source = path.join(sources, 'clafer-vscode');
  const realRequire = createRequire(path.join(source, 'extension.js'));
  const manifest = realRequire('./package.json');
  const defaults = manifest.contributes.configuration.properties;
  const work = model('editor');
  const commands = new Map(), errors = [];
  let settings = {}, completed;
  const disposable = { dispose() {} };
  const uri = { fsPath: path.join(work, 'model.cfr'), toString() { return this.fsPath; } };
  const document = { uri, languageId: 'clafer', isUntitled: false, isDirty: false };
  const config = { get: (key, fallback) => key === 'toolsPath' ? bundle : key === 'languageServer' ? false
    : settings[key] ?? defaults['clafer.' + key]?.default ?? fallback };
  const vscode = {
    workspace: { getConfiguration: () => config, onDidChangeConfiguration: () => disposable,
      onDidSaveTextDocument: () => disposable, onDidCloseTextDocument: () => disposable },
    window: { activeTextEditor: { document }, createOutputChannel: () => ({ ...disposable, append() {}, appendLine() {}, show() {}, error() {} }),
      setStatusBarMessage: message => completed(message),
      showErrorMessage: message => { errors.push(message); return Promise.resolve(); } },
    commands: { registerCommand: (name, callback) => { commands.set(name, callback); return disposable; } },
    languages: { createDiagnosticCollection: () => ({ ...disposable, set() {}, delete() {} }), registerDocumentSymbolProvider: () => disposable },
    SymbolKind: {},
  };
  const context = { module: { exports: {} }, process, require: name => {
    if (name === 'vscode') return vscode;
    if (name === 'vscode-languageclient/node') return {};
    if (name === 'child_process') return { ...childProcess, spawn: spawnWith(hasLauncher) };
    return realRequire(name);
  } };
  vm.runInNewContext(fs.readFileSync(path.join(source, 'extension.js'), 'utf8'), context);
  context.module.exports.activate({ subscriptions: [] });
  async function command(name) {
    const done = new Promise(resolve => completed = resolve);
    await commands.get(name)();
    assert.deepEqual(errors, []);
    assert.equal(await bounded(done), 'Clafer: compiled');
    assert.equal(invocations.at(-1).code, 0, invocations.at(-1).output);
  }
  await command('clafer.compile');
  for (const suffix of ['als', 'html', 'des.cfr']) assert.ok(fs.statSync(path.join(work, 'model.' + suffix)).size);
  // Native-format validation needs no separately installed Alloy Analyzer validator.
  settings = { arguments: ['-m', 'json', '-m', 'clafer'] };
  await command('clafer.validate');
  assert.ok(JSON.parse(fs.readFileSync(path.join(work, 'model.json'))).iModule);
  const last = invocations.at(-1);
  assert.ok(last.commandLine !== null
    ? last.commandLine.includes('"--tooldir=' + bundle + '"')
    : last.args.includes('--tooldir=' + bundle));
}

async function web(name) {
  const server = path.join(sources, name, 'Server');
  const commonSource = path.join(sources, 'ClaferToolsUICommonPlatform');
  const work = model(name);
  const session = { windowKey: name, folder: work, file: path.join(work, 'model'), freshError: '' };
  let core;
  const readConfig = file => JSON.parse(fs.readFileSync(path.join(server, file), 'utf8'));
  function load(file) {
    const module = { exports: {} };
    const context = { module, process, setTimeout, clearTimeout, __dirname: path.join(server, 'commons'),
      console: { log() {} }, require: name => {
        if (name.startsWith('./../')) return readConfig(name.slice(5));
        if (name === './core_lib') return core;
        if (name === 'child_process') return { ...childProcess, spawn: spawnWith(false) };
        // Startup upload cleanup is outside this test; real model/artifact I/O remains intact.
        if (name === 'fs') return { ...fs, readdirSync: () => [] };
        if (['express', 'multer', 'express-rate-limit'].includes(name)) return {};
        return require(name);
      } };
    vm.runInNewContext(fs.readFileSync(path.join(commonSource, file), 'utf8'), context);
    return module.exports;
  }
  core = load('core_lib.js');
  core.getProcess = () => session;
  const common = load('common_lib.js');
  core.addDependency('clafer', ['-V'], 'Clafer Compiler', true);
  await bounded(new Promise(resolve => core.runWithDependencyCheck(resolve)));
  assert.equal(invocations.at(-1).code, 0, invocations.at(-1).output);
  await bounded(new Promise(resolve => common.runClaferCompiler(name, [], [path.join(work, 'model.cfr')], resolve)));
  assert.equal(session.compiler_code, 0, session.compiler_message);
  for (const code of Object.values(session.compiler_codes)) assert.equal(code, 0, session.compiler_message);
  const formats = readConfig('Formats/formats.json').formats;
  assert.equal(session.compiled_formats.length, formats.length);
  for (const format of session.compiled_formats) {
    assert.equal(format.message, 'OK', name + ': ' + format.id);
    assert.ok(format.result.length, name + ': empty ' + format.id);
  }
  if (name === 'ClaferIDE') {
    assert.equal(session.compiler_codes.core, 0);
    assert.match(fs.readFileSync(path.join(work, 'model.core.cfr'), 'utf8'), /OPTIONS --explicit/);
  }
  fs.writeFileSync(path.join(work, 'model.cfr'), 'A : Missing\n');
  await bounded(new Promise(resolve => common.runClaferCompiler(name, [], [path.join(work, 'model.cfr')], resolve)));
  assert.equal(session.compiler_code, 1, session.compiler_message);
  assert.match(session.compiler_message, /Missing/);
  for (const format of session.compiled_formats) {
    const spec = formats.find(f => f.id === format.id);
    if (String(spec.shows_compilation_errors) === 'true') {
      assert.equal(format.message, 'OK', name + ': missing error presentation');
      assert.match(format.result, /class="error"/);
    } else {
      assert.equal(format.message, 'compile_error', name + ': stale output after failure');
      assert.equal(format.result, '');
    }
  }

}

(async () => {
  try {
    await editor();
    for (const name of ['ClaferIDE', 'ClaferConfigurator', 'ClaferMooVisualizer']) await web(name);
    console.log('Installed editor and web compiler integrations passed');
  } finally {
    for (const child of children) child.kill();
  }
})().catch(error => { console.error(error); process.exitCode = 1; });
