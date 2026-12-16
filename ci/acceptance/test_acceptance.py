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
                                  'scope': 'native-release-workflows'})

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


if __name__ == '__main__': unittest.main()
