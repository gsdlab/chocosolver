"""Exercise the real Java installation and its consumers without a Haskell compiler."""
import argparse
import json
import os
from pathlib import Path
import queue
import shutil
import subprocess
import sys
import tempfile
import threading

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from retirement import Suite, require


def isolated_environment(suite):
    runtime = suite.directory / 'runtime commands'
    runtime.mkdir()
    if os.name != 'nt':
        (runtime / 'java').symlink_to(Path(suite.java).resolve())
        for name in ('dirname', 'readlink', 'uname', 'dot'):
            executable = shutil.which(name)
            if executable:
                (runtime / name).symlink_to(executable)
        paths = [suite.bundle, suite.shim, runtime]
    else:
        paths = [suite.bundle, suite.shim, Path(suite.java).parent, runtime, Path(os.environ['SystemRoot']) / 'System32']
    suite.env['PATH'] = os.pathsep.join(map(str, paths))
    for name in ('ghc', 'runghc', 'cabal', 'stack'):
        require(shutil.which(name, path=suite.env['PATH']) is None, 'Unexpected Haskell build tool on isolated PATH')
    # The Haskell clafer and claferIG executables are blocked by tested tripwires;
    # the positive control proves they record attempted use.
    for name in ('clafer', 'claferIG'):
        require(Path(shutil.which(name, path=suite.env['PATH'])).parent == suite.shim,
                'The isolated Haskell-tool lookup must resolve only the tripwire: ' + name)


def language_server(suite):
    messages = queue.Queue()
    command = [str(suite.bundle / 'clafer-ls')] if os.name != 'nt' else [suite.java, '-jar', str(suite.bundle / 'clafer-ls.jar')]
    with (suite.directory / 'language-server.log').open('wb') as errors:
        child = subprocess.Popen(command,
                                 cwd=suite.directory, env=suite.env, stdin=subprocess.PIPE,
                                 stdout=subprocess.PIPE, stderr=errors)
        def read():
            try:
                while True:
                    headers = {}
                    while True:
                        line = child.stdout.readline()
                        if not line:
                            return messages.put(RuntimeError('Language server closed its output'))
                        if line in (b'\r\n', b'\n'):
                            break
                        key, value = line.decode('ascii').split(':', 1)
                        headers[key.lower()] = value.strip()
                    length = int(headers['content-length'])
                    body = child.stdout.read(length)
                    if len(body) != length:
                        raise RuntimeError('Truncated language-server response')
                    messages.put(json.loads(body))
            except Exception as error:
                messages.put(error)
        threading.Thread(target=read, daemon=True).start()
        def send(method, params=None, identifier=None):
            value = {'jsonrpc': '2.0', 'method': method}
            if params is not None:
                value['params'] = params
            if identifier is not None:
                value['id'] = identifier
            data = json.dumps(value, ensure_ascii=False).encode('utf-8')
            child.stdin.write(f'Content-Length: {len(data)}\r\n\r\n'.encode() + data)
            child.stdin.flush()
        def receive(predicate):
            # Bound the entire response wait, including unrelated notifications.
            import time
            deadline = time.monotonic() + 30
            while True:
                value = messages.get(timeout=max(0.001, deadline - time.monotonic()))
                if isinstance(value, Exception):
                    raise value
                if predicate(value):
                    return value
                if time.monotonic() >= deadline:
                    raise TimeoutError('Language-server response timed out')
        try:
            send('initialize', {'processId': None, 'rootUri': None, 'capabilities': {}}, 1)
            initialized = receive(lambda m: m.get('id') == 1)
            require(initialized.get('result', {}).get('capabilities', {}).get('documentSymbolProvider'),
                    'Installed language server did not initialize')
            send('initialized', {})
            uri = (suite.directory / 'editor model.cfr').as_uri()
            send('textDocument/didOpen', {'textDocument': {'uri': uri, 'languageId': 'clafer', 'version': 1,
                                                          'text': '// résumé\nA\n  child ?\n'}})
            diagnostics = receive(lambda m: m.get('method') == 'textDocument/publishDiagnostics')
            require(not diagnostics['params']['diagnostics'], 'Valid model has editor diagnostics')
            send('textDocument/documentSymbol', {'textDocument': {'uri': uri}}, 2)
            symbols = receive(lambda m: m.get('id') == 2)
            require(any(s.get('name') == 'A' for s in symbols.get('result', [])), 'Installed server lost the outline')
            send('textDocument/didChange', {'textDocument': {'uri': uri, 'version': 2},
                                          'contentChanges': [{'text': 'A : Missing\n'}]})
            diagnostics = receive(lambda m: m.get('method') == 'textDocument/publishDiagnostics')
            require(any('Missing' in d['message'] for d in diagnostics['params']['diagnostics']),
                    'Installed server lost semantic diagnostics')
            send('shutdown', identifier=3)
            require('error' not in receive(lambda m: m.get('id') == 3), 'Language-server shutdown failed')
            send('exit')
            require(child.wait(timeout=15) == 0, 'Language server did not exit cleanly')
            require(not suite.attempts.exists(), 'Language server attempted Haskell fallback')
            suite.results.append({'case': 'installed-language-server', 'status': 'native'})
        finally:
            if child.poll() is None:
                child.kill()
                child.wait(timeout=10)
            child.stdin.close()
            child.stdout.close()


def verify_consumers(suite, consumers, manifest=None):
    node = shutil.which('node')
    require(node, 'Node is required for editor/web integration tests')
    manifest = manifest if manifest is not None else json.loads(Path(__file__).with_name('consumers.json').read_text())
    common_revision = manifest['ClaferToolsUICommonPlatform']['revision']
    for name, source in manifest.items():
        checkout = consumers / name
        actual = subprocess.check_output(['git', '-C', str(checkout), 'rev-parse', 'HEAD'], text=True).strip()
        require(actual == source['revision'], 'Unexpected consumer revision: ' + name)
        require(not subprocess.check_output(['git', '-C', str(checkout), 'status', '--porcelain', '--untracked-files=no']),
                'Modified consumer sources: ' + name)
        if name in ('ClaferIDE', 'ClaferConfigurator', 'ClaferMooVisualizer'):
            entry = subprocess.check_output(['git', '-C', str(checkout), 'ls-tree', 'HEAD', 'Server/commons'], text=True).split()
            require(len(entry) >= 3 and entry[2] == common_revision,
                    f'{name} Server/commons pin does not match ClaferToolsUICommonPlatform ({common_revision})')
    run = subprocess.run([node, str(Path(__file__).with_name('consumers.cjs')), str(consumers),
                          str(suite.bundle), str(suite.directory / 'consumer models')], env=suite.env,
                         capture_output=True, text=True, encoding='utf-8', timeout=240)
    require(run.returncode == 0 and not suite.attempts.exists(), 'Installed consumers failed\n' + run.stdout + run.stderr)
    suite.results.append({'case': 'installed-editor-and-web-consumers', 'status': 'native'})


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('root', type=Path)
    parser.add_argument('--consumers', type=Path, required=True)
    parser.add_argument('--wiki-adapter', type=Path)
    parser.add_argument('--ghc', default='ghc')
    parser.add_argument('--report', type=Path)
    args = parser.parse_args()
    root = args.root.resolve()
    with tempfile.TemporaryDirectory(prefix='clafer installation ') as temporary:
        directory = Path(temporary).resolve()
        bundle = directory / 'installed Java tools'
        # Exercise the supported installer rather than assembling an imitation bundle.
        installed = subprocess.run(['make', 'install', 'to=' + bundle.as_posix()], cwd=root,
                                   stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True, timeout=60)
        require(installed.returncode == 0, 'Installation failed\n' + installed.stdout)
        require(all((bundle / (name + '.jar')).is_file() for name in ('claferc', 'clafersg', 'clafer-ls')),
                'Installation is incomplete')
        if os.name != 'nt':
            require(all((bundle / name).is_file() and os.access(bundle / name, os.X_OK) for name in ('claferc', 'clafersg', 'clafer-ls')),
                    'Installed Unix launchers are missing or not executable')
        checks = directory / 'checks'; checks.mkdir()
        suite = Suite(root, checks, installed=bundle)
        isolated_environment(suite)
        suite.detector_control()
        suite.attempts.unlink()
        suite.native()
        language_server(suite)
        verify_consumers(suite, args.consumers.resolve())
        if args.wiki_adapter:
            suite.wiki_adapter(args.wiki_adapter.resolve(), args.ghc)
        report = {'version': 1, 'installation_checks_passed': True,
                  'wiki_adapter_checked': args.wiki_adapter is not None, 'cases': suite.results}
        if args.report:
            args.report.parent.mkdir(parents=True, exist_ok=True)
            args.report.write_text(json.dumps(report, indent=2) + '\n', encoding='utf-8')
    print('Installed Java tools and consumer integrations passed')


if __name__ == '__main__':
    main()
