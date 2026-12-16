import contextlib
import hashlib
import io
import json
import os
from pathlib import Path
import subprocess
import tempfile
import unittest
from unittest.mock import patch

import preflight


class PreflightTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory(prefix='deployment with spaces ')
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        self.bundle = self.root / 'Java tools'; self.bundle.mkdir()
        for name in preflight.JARS:
            (self.bundle / name).write_bytes(b'candidate test fixture')
        for name in preflight.TOOLS:
            p = self.bundle / (name + ('.cmd' if os.name == 'nt' else ''))
            p.write_text('not executed'); p.chmod(0o755)
        self.manifest = {'version': '0.6.1', 'files': {p.name: hashlib.sha256(p.read_bytes()).hexdigest() for p in self.bundle.iterdir()}}
        (self.bundle / 'manifest.json').write_text(json.dumps(self.manifest))

    def config(self, name, content):
        path = self.root / name
        path.write_text(content if isinstance(content, str) else json.dumps(content), encoding='utf-8')
        return path

    def audit(self):
        audit = preflight.Audit(self.bundle); audit.bundle()
        return audit

    def codes(self, audit):
        return {f['code'] for f in audit.findings}

    def test_jsonc_preserves_urls_escapes_and_string_comments(self):
        original = {'url': 'https://host/model//name', 'quote': '"/*literal*/', 'windows': 'C:\\tools\\clafer'}
        data = json.dumps(original)[:-1] + ', // comment\n /* comment */ }'
        self.assertEqual(preflight.jsonc(data), original)
        with self.assertRaises(ValueError): preflight.jsonc('{"compiler":"claferc","compiler":"clafer"}')

    def test_layers_legacy_commands_and_native_settings(self):
        audit = self.audit()
        old = self.config('legacy.code-workspace', {'settings': {'clafer.compiler': 'clafer', 'clafer.toolsPath': str(self.root / 'old'),
                          'clafer.arguments': ['-m', 'CHOCO'], '[clafer]': {'clafer.arguments': ['--mode=AlloyLtl']}}})
        audit.config('vscode', old)
        self.assertTrue({'legacy-compiler', 'different-tools', 'retired-output'} <= self.codes(audit))
        native = self.config('native.json', {'clafer.compiler': 'claferc', 'clafer.toolsPath': str(self.bundle),
                                            'clafer.arguments': ['-m', 'alloy', '-m', 'html']})
        clean = self.audit(); clean.config('vscode', native)
        self.assertEqual(clean.findings, [])

    def test_retired_argument_spellings_and_reader_remains_allowed(self):
        for args in (['-mchoco'], ['-omchoco'], ['-sm', 'choco'], ['-m=Choco'], ['--mo', 'CHOCO'], ['--mod=AlloyLtl'], ['--haskell-frontend']):
            audit = self.audit(); audit.arguments(args, 'config', 'args')
            self.assertTrue(self.codes(audit), args)
        audit = self.audit(); audit.arguments(['--backend', 'choco', '--file', 'existing.js'], 'config', 'args')
        self.assertEqual(audit.findings, [])

    def test_empty_vscode_falsy_tools_path_missing_compiler_and_untracked_launcher(self):
        audit = self.audit(); audit.config('vscode', self.config('empty.json', {'editor.fontSize': 14}))
        self.assertEqual(self.codes(audit), {'implicit-compiler', 'implicit-tools'})
        for bad in (False, 0, [], {}):
            audit = self.audit(); audit.config('vscode', self.config('bad-tools.json', {'clafer.compiler': 'claferc', 'clafer.toolsPath': bad}))
            self.assertIn('invalid-tools', self.codes(audit))
        audit = self.audit(); audit.compiler(str(self.bundle / 'claferc.exe'), 'wiki', 'CLAFERC', wiki=True)
        self.assertIn('missing-compiler', self.codes(audit))
        launcher = 'claferc' + ('.cmd' if os.name == 'nt' else '')
        del self.manifest['files'][launcher]
        (self.bundle / 'manifest.json').write_text(json.dumps(self.manifest), encoding='utf-8')
        self.assertIn('bundle-missing-tool', self.codes(self.audit()))

    def test_editor_jar_is_not_a_valid_compiler_selector(self):
        audit = self.audit()
        audit.compiler(str(self.bundle / 'claferc.jar'), 'editor', 'compiler', editor=True)
        self.assertIn('editor-compiler', self.codes(audit))

    def test_sublime_web_backends_and_wiki_contracts(self):
        audit = self.audit()
        audit.config('sublime', self.config('settings.sublime-settings', {'compiler': 'clafer', 'tools_path': '', 'clafer_args': ['-m', 'choco']}))
        audit.config('web', self.config('web.json', {'compiler': str(self.bundle / 'claferc.jar'), 'secret': 'DO_NOT_PRINT'}))
        audit.config('backends', self.config('backends.json', {'backends': [
            {'tool': 'claferIG', 'accepted_format': 'clafer_source'},
            {'tool': 'clafersg', 'accepted_format': 'choco', 'tool_args': ['--file=$filepath$']}]}))
        audit.compiler(str(self.bundle / 'claferc.jar'), 'wiki', 'CLAFERC', wiki=True)
        self.assertTrue({'legacy-compiler','legacy-claferig','export-consumer','wiki-jar'} <= self.codes(audit))
        self.assertNotIn('DO_NOT_PRINT', json.dumps(audit.report()))
        self.assertEqual(next(f['severity'] for f in audit.findings if f['code'] == 'legacy-claferig'), 'review')

    def test_malformed_missing_and_wrong_typed_configs_fail_closed(self):
        for content in ('{ broken', '[]', '{"compiler":"a","compiler":"b"}'):
            audit = self.audit(); audit.config('web', self.config('bad.json', content))
            self.assertIn('unreadable-config', self.codes(audit))
        audit = self.audit(); audit.config('vscode', self.root / 'missing.json')
        self.assertIn('unreadable-config', self.codes(audit))
        audit = self.audit(); audit.config('sublime', self.config('wrong.json', {'compiler': [], 'clafer_args': '-m choco'}))
        self.assertTrue({'invalid-compiler', 'invalid-arguments'} <= self.codes(audit))

    def test_bundle_corruption_and_manifest_escape_are_reported(self):
        (self.bundle / 'claferc.jar').write_bytes(b'old version')
        self.assertIn('bundle-integrity', self.codes(self.audit()))
        self.manifest['files']['../outside'] = '0' * 64
        (self.bundle / 'manifest.json').write_text(json.dumps(self.manifest))
        self.assertIn('bundle-manifest', self.codes(self.audit()))

    def test_missing_manifest_and_missing_required_tools(self):
        del self.manifest['files']['clafersg.jar']
        (self.bundle / 'manifest.json').write_text(json.dumps(self.manifest))
        self.assertIn('bundle-missing-tool', self.codes(self.audit()))
        (self.bundle / 'manifest.json').unlink()
        self.assertIn('bundle-manifest', self.codes(self.audit()))

    def test_runtime_errors_old_java_and_timeouts_are_failures(self):
        def probe(version='21', bits='64', code=0):
            return lambda *a, **kw: subprocess.CompletedProcess(a, code, '', f'java.specification.version = {version}\nsun.arch.data.model = {bits}\n')
        audit = self.audit(); audit.runtime(java='selected-java', probe=probe())
        self.assertNotIn('java-runtime', self.codes(audit))
        for kwargs in ({'version':'17'}, {'bits':'32'}, {'code':1}, {'version':'unknown'}):
            audit = self.audit(); audit.runtime(java='selected-java', probe=probe(**kwargs))
            self.assertIn('java-runtime', self.codes(audit))
        audit = self.audit()
        def timeout(*a, **kw): raise subprocess.TimeoutExpired('java', 20)
        audit.runtime(java='selected-java', probe=timeout)
        self.assertIn('java-runtime', self.codes(audit))
        with patch('preflight.shutil.which', return_value=None):
            audit = self.audit(); audit.runtime(java='java', diagrams=True, probe=probe())
            self.assertIn('graphviz-runtime', self.codes(audit))

    def test_inspection_never_runs_configured_commands_or_changes_inputs(self):
        script = self.config('danger.sh', '#!/bin/sh\nexit 99\n')
        config = self.config('config.json', {'compiler': str(script), 'private': 'HIDDEN_TOKEN'})
        docker = self.config('Dockerfile', '# clafer in a comment\nRUN clafer -m choco model.cfr\nENV TOKEN=HIDDEN_TOKEN\n')
        before = {p: p.read_bytes() for p in self.root.rglob('*') if p.is_file()}
        with patch('preflight.subprocess.run', side_effect=AssertionError('Must not execute anything')):
            audit = self.audit(); audit.config('web', config); audit.deployment_file(docker)
        self.assertEqual(before, {p:p.read_bytes() for p in self.root.rglob('*') if p.is_file()})
        self.assertTrue({'custom-compiler','legacy-command','retired-output','deployment-static-only'} <= self.codes(audit))
        report = json.dumps(audit.report())
        self.assertNotIn('HIDDEN_TOKEN', report)
        self.assertNotIn('RUN clafer', report)
        self.assertFalse(audit.report()['deployment_retirement_declared'])

    def test_cli_json_is_machine_readable_and_unchecked_runtime_is_not_green(self):
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            code = preflight.main(['--tools', str(self.bundle), '--format', 'json'])
        report = json.loads(out.getvalue())
        self.assertEqual(code, 1)
        self.assertFalse(report['runtime_checked'])
        self.assertIn('runtime-unchecked', {f['code'] for f in report['findings']})


if __name__ == '__main__': unittest.main()
