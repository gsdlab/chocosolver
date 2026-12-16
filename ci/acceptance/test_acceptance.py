"""Negative controls for the final release gate; partial/mismatched runs must fail."""
import copy
import importlib.util
import json
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch

CI = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(CI))
spec = importlib.util.spec_from_file_location('acceptance_runner', CI / 'acceptance.py')
acceptance = importlib.util.module_from_spec(spec)
spec.loader.exec_module(acceptance)


class AcceptanceTest(unittest.TestCase):
    def setUp(self):
        self.work = tempfile.TemporaryDirectory(); self.addCleanup(self.work.cleanup)
        self.directory = Path(self.work.name); self.reports = self.directory / 'reports'; self.reports.mkdir()
        self.manifest = {'consumer': {'revision': 'a' * 40}}
        self.enterContext(patch.object(acceptance, 'pins', return_value=self.manifest))
        self.expected = 'b' * 64
        self.result = self.directory / 'result.json'
        for component in acceptance.COMPONENTS:
            self.write(component, {'version': 1, 'component': component, 'status': 'passed',
                                  'archive_sha256': self.expected, 'consumers': self.manifest,
                                  'bundle_manifest': {'version': '0.6.1', 'files': {'claferc.jar': 'c' * 64}},
                                  'scope': 'native-release-workflows', 'alloy_terminal_upgrade_checks_passed': True,
                                  'compiler_retirement_checks_passed': True, 'alloy_retirement_checks_passed': True, 'remaining_fallbacks': []})

    def write(self, component, report):
        (self.reports / (component + '.json')).write_text(json.dumps(report))

    def change(self, key, value):
        p = self.reports / 'installation.json'; report = json.loads(p.read_text()); report[key] = value
        self.write('installation', report)

    def finish(self):
        acceptance.aggregate(self.reports, self.expected, self.result)

    def test_complete_gate_does_not_claim_full_haskell_retirement(self):
        self.finish()
        report = json.loads(self.result.read_text())
        self.assertTrue(report['native_release_accepted'])
        self.assertFalse(report['haskell_retirement_declared'])
        self.assertTrue(report['compiler_retirement_ready'])

    def test_native_smoke_cannot_substitute_for_strict_retirement(self):
        self.change('compiler_retirement_checks_passed', False)
        with self.assertRaisesRegex(RuntimeError, 'Strict compiler retirement'): self.finish()

    def test_missing_editor_terminal_coverage_prevents_acceptance(self):
        file = self.reports / 'clafer-vscode.json'; report = json.loads(file.read_text())
        del report['alloy_terminal_upgrade_checks_passed']
        self.write('clafer-vscode', report)
        with self.assertRaisesRegex(RuntimeError, 'Real Alloy terminal and upgrade'): self.finish()

    def test_missing_alloy_coverage_prevents_acceptance(self):
        self.change('alloy_retirement_checks_passed', False)
        with self.assertRaisesRegex(RuntimeError, 'Packaged Alloy retirement'): self.finish()

    def test_remaining_fallback_prevents_retirement(self):
        self.change('remaining_fallbacks', [{'id': 'unexpected-dependency'}])
        with self.assertRaisesRegex(RuntimeError, 'Strict compiler retirement'): self.finish()

    def test_missing_consumer_is_failure(self):
        (self.reports / 'claferwiki.json').unlink()
        with self.assertRaisesRegex(RuntimeError, 'missing'): self.finish()

    def test_duplicate_consumer_is_failure(self):
        (self.reports / 'duplicate.json').write_text((self.reports / 'installation.json').read_text())
        with self.assertRaisesRegex(RuntimeError, 'duplicated'): self.finish()

    def test_failed_consumer_is_failure(self):
        self.change('status', 'failed')
        with self.assertRaisesRegex(RuntimeError, 'failed'): self.finish()

    def test_different_archive_is_failure(self):
        self.change('archive_sha256', 'd' * 64)
        with self.assertRaisesRegex(RuntimeError, 'archives'): self.finish()

    def test_different_consumer_revision_is_failure(self):
        manifest = copy.deepcopy(self.manifest); manifest['consumer']['revision'] = 'e' * 40
        self.change('consumers', manifest)
        with self.assertRaisesRegex(RuntimeError, 'revisions'): self.finish()

    def test_different_bundle_contents_is_failure(self):
        self.change('bundle_manifest', {'files': {'claferc.jar': 'f' * 64}})
        with self.assertRaisesRegex(RuntimeError, 'contents'): self.finish()

    def test_archive_corruption_fails_before_running_a_consumer(self):
        archive = self.directory / 'candidate.tar.gz'; archive.write_bytes(b'corrupt')
        report = self.directory / 'failed.json'
        with self.assertRaisesRegex(RuntimeError, 'checksum'):
            acceptance.run('installation', archive, self.expected, self.directory, report)
        self.assertEqual(json.loads(report.read_text())['status'], 'failed')

    def test_aggregate_rejects_empty_expected_checksum_and_empty_bundle_manifest(self):
        with self.assertRaisesRegex(RuntimeError, 'SHA-256'):
            acceptance.aggregate(self.reports, '', self.result)
        for component in acceptance.COMPONENTS:
            p = self.reports / (component + '.json'); report = json.loads(p.read_text())
            report['bundle_manifest'] = {'version': '0.6.1', 'files': {}}
            self.write(component, report)
        with self.assertRaisesRegex(RuntimeError, 'contents'):
            self.finish()

    def test_bundle_integrity_rejects_extra_or_modified_files(self):
        bundle = self.directory / 'bundle'; bundle.mkdir()
        (bundle / 'claferc.jar').write_bytes(b'jar')
        manifest = {'version': '0.6.1', 'files': {'claferc.jar': acceptance.digest(bundle / 'claferc.jar')}}
        (bundle / 'manifest.json').write_text(json.dumps(manifest), encoding='utf-8')
        acceptance.verify_bundle_unchanged(bundle, manifest)
        (bundle / 'injected.jar').write_bytes(b'extra')
        with self.assertRaisesRegex(RuntimeError, 'altered'):
            acceptance.verify_bundle_unchanged(bundle, manifest)
        (bundle / 'injected.jar').unlink()
        (bundle / 'claferc.jar').write_bytes(b'modified')
        with self.assertRaisesRegex(RuntimeError, 'modified'):
            acceptance.verify_bundle_unchanged(bundle, manifest)

    def test_sublime_unittest_log_rejects_zero_or_skipped_tests(self):
        acceptance.verify_unittest_log('test_ok ... ok\n\nRan 3 tests in 0.100s\n\nOK\n')
        with self.assertRaisesRegex(RuntimeError, 'no tests'):
            acceptance.verify_unittest_log('Ran 0 tests in 0.000s\n\nOK\n')
        with self.assertRaisesRegex(RuntimeError, 'skipped'):
            acceptance.verify_unittest_log('test_x ... skipped\n\nRan 1 test in 0.001s\n\nOK (skipped=1)\n')

    def test_node_test_log_rejects_zero_or_skipped_tests(self):
        acceptance.verify_node_test_log('ℹ tests 18\nℹ pass 18\nℹ fail 0\nℹ cancelled 0\nℹ skipped 0\n')
        acceptance.verify_node_test_log('# tests 18\n# pass 18\n# fail 0\n# cancelled 0\n# skipped 0\n')
        with self.assertRaisesRegex(RuntimeError, 'no tests'):
            acceptance.verify_node_test_log('ℹ tests 0\nℹ pass 0\nℹ fail 0\nℹ cancelled 0\nℹ skipped 0\n')
        with self.assertRaisesRegex(RuntimeError, 'skipped'):
            acceptance.verify_node_test_log('ℹ tests 18\nℹ pass 17\nℹ fail 0\nℹ cancelled 0\nℹ skipped 1\n')

    def test_suite_does_not_modify_installed_bundle(self):
        bundle = self.directory / 'bundle'; bundle.mkdir()
        (bundle / 'claferc.jar').write_bytes(b'jar')
        manifest = {'version': '0.6.1', 'files': {'claferc.jar': acceptance.digest(bundle / 'claferc.jar')}}
        (bundle / 'manifest.json').write_text(json.dumps(manifest), encoding='utf-8')
        checks = self.directory / 'checks'; checks.mkdir()
        suite = acceptance.Suite(acceptance.ROOT, checks, installed=bundle)
        self.assertNotEqual(suite.trap.parent, bundle)
        suite.detector_control()
        acceptance.verify_bundle_unchanged(bundle, manifest)

    def test_archive_rejects_retired_tool_even_with_valid_checksum(self):
        import zipfile
        for tool in ('clafer', 'claferIG', 'claferig', 'CLAFERIG.EXE', 'claferIG.exe', 'claferIG.cmd', 'claferIG.bat'):
            with self.subTest(tool=tool):
                bundle = self.directory / tool; bundle.mkdir()
                names = [name + suffix for name in ('claferc', 'clafersg', 'clafer-ls')
                         for suffix in ('', '.cmd', '.jar')] + [tool]
                for name in names: (bundle / name).write_bytes(b'fixture')
                manifest = {'files': {name: acceptance.digest(bundle / name) for name in names}}
                (bundle / 'manifest.json').write_text(json.dumps(manifest))
                archive = self.directory / (tool + '.zip')
                with zipfile.ZipFile(archive, 'w') as package:
                    for entry in bundle.iterdir():
                        info = zipfile.ZipInfo('bundle/' + entry.name)
                        info.external_attr = 0o100755 << 16
                        package.writestr(info, entry.read_bytes())
                with self.assertRaisesRegex(RuntimeError, 'legacy compiler/toolchain'):
                    acceptance.extract(archive, self.directory / (tool + '-extracted'))

    def test_vscode_reports_require_both_passing_profiles(self):
        repo = self.directory / 'clafer-vscode'
        results = repo / 'test-results/extension-host'
        results.mkdir(parents=True)
        (results / 'compiler.json').write_text(json.dumps({'profile': 'compiler', 'status': 'passed', 'checks': ['ok']}), encoding='utf-8')
        with self.assertRaisesRegex(RuntimeError, 'language-server'):
            acceptance.verify_vscode_reports(repo)
        (results / 'language-server.json').write_text(json.dumps({'profile': 'language-server', 'status': 'passed', 'checks': []}), encoding='utf-8')
        with self.assertRaisesRegex(RuntimeError, 'did not pass'):
            acceptance.verify_vscode_reports(repo)
        (results / 'language-server.json').write_text(json.dumps({'profile': 'language-server', 'status': 'passed', 'checks': ['ok']}), encoding='utf-8')
        acceptance.verify_vscode_reports(repo)

    def test_upgrade_consumer_pin_matches_acceptance_manifest(self):
        acceptance_manifest = json.loads((CI / 'acceptance/consumers.json').read_text(encoding='utf-8'))
        upgrade_pin = json.loads((CI / 'upgrade/consumer.json').read_text(encoding='utf-8'))
        self.assertEqual(upgrade_pin['repository'], acceptance_manifest['clafer-vscode']['repository'])
        self.assertEqual(upgrade_pin['revision'], acceptance_manifest['clafer-vscode']['revision'])


if __name__ == '__main__': unittest.main()
