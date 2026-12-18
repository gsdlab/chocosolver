"""Failure controls for the upgrade acceptance driver."""
import importlib.util
import json
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

spec = importlib.util.spec_from_file_location('upgrade_acceptance', Path(__file__).with_name('verify.py'))
upgrade = importlib.util.module_from_spec(spec); spec.loader.exec_module(upgrade)


class UpgradeTest(unittest.TestCase):
    def test_corrupt_candidate_fails_before_configuration_changes(self):
        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp); archive = root / 'candidate.zip'; archive.write_bytes(b'broken')
            report = root / 'report.json'
            with patch.object(upgrade, 'extract', side_effect=AssertionError('Must not unpack')):
                with self.assertRaisesRegex(RuntimeError, 'checksum'):
                    upgrade.run(archive, '0' * 64, report)
            self.assertEqual(json.loads(report.read_text())['status'], 'failed')
            self.assertFalse(json.loads(report.read_text())['deployment_migrated'])

    def test_incomplete_user_only_update_is_not_accepted(self):
        with tempfile.TemporaryDirectory() as temp:
            path = Path(temp) / 'settings.json'
            upgrade.write_json(path, {'clafer.compiler':'clafer', 'clafer.arguments':['-m','choco'], 'custom': {'keep':True}})
            upgrade.change_selected_settings(path, {'clafer.compiler':'claferc'})
            value = json.loads(path.read_text())
            self.assertEqual(value['custom'], {'keep':True})
            self.assertEqual(value['clafer.arguments'], ['-m','choco'])
            audit = upgrade.Audit(temp); audit.config('vscode', path)
            self.assertIn('retired-output', {f['code'] for f in audit.findings})

    def test_launcher_command_uses_archive_launchers_on_unix_and_windows(self):
        bundle = Path('/opt/clafer tools')
        with patch.object(upgrade.os, 'name', 'posix'):
            self.assertEqual(upgrade.launcher_command(bundle, 'clafersg', ['--file', 'a.cfr']),
                             [str(bundle / 'clafersg'), '--file', 'a.cfr'])
        with patch.object(upgrade.os, 'name', 'nt'):
            self.assertEqual(upgrade.launcher_command(bundle, 'claferc', ['-m', 'choco', 'a.cfr']),
                             ['cmd.exe', '/d', '/c', 'call', str(bundle / 'claferc.cmd'), '-m', 'choco', 'a.cfr'])

    def test_main_passes_resolved_paths(self):
        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp); archive = root / 'candidate.tar.gz'; report = root / 'report.json'
            with patch.object(upgrade, 'run') as run:
                upgrade.main(['--archive', str(archive), '--sha256', '0' * 64, '--report', str(report)])
            run.assert_called_once_with(archive.resolve(), '0' * 64, report.resolve())

if __name__ == '__main__': unittest.main()
