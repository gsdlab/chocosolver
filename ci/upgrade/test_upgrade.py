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
    def test_corrupt_candidate_fails_before_editor_or_configuration_changes(self):
        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp); archive = root / 'candidate.zip'; archive.write_bytes(b'broken')
            consumer = root / 'consumer'; report = root / 'report.json'
            with patch.object(upgrade, 'host', side_effect=AssertionError('Must not launch')):
                with self.assertRaisesRegex(RuntimeError, 'checksum'):
                    upgrade.run(archive, '0' * 64, consumer, report)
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

    def test_verify_settings_preserved_catches_clafer_and_workspace_changes_but_allows_vscode_internal_keys(self):
        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp)
            user = root / 'user.json'; workspace = root / 'workspace.json'
            upgrade.write_json(user, {'clafer.compiler': 'claferc', 'editor.fontSize': 17,
                                      'files.exclude': {'**/old': True}, 'extensions.autoUpdate': False})
            upgrade.write_json(workspace, {'clafer.arguments': ['-m', 'alloy'], 'editor.tabSize': 3})
            before_user, before_workspace = user.read_bytes(), workspace.read_bytes()
            upgrade.verify_settings_preserved(user, before_user, workspace, before_workspace, 'unchanged')
            # VS Code workbench migrating/adding an unrelated built-in key must not cause a false failure.
            upgrade.write_json(user, {'clafer.compiler': 'claferc', 'editor.fontSize': 17,
                                      'files.exclude': {'**/old': True}, 'extensions.autoUpdate': 'none',
                                      'chat.commandCenter.enabled': False})
            upgrade.verify_settings_preserved(user, before_user, workspace, before_workspace, 'vscode-internal')
            # Mutating any clafer.* key, user preference, or workspace byte must fail.
            upgrade.write_json(user, {'clafer.compiler': 'clafer', 'editor.fontSize': 17, 'files.exclude': {'**/old': True}})
            with self.assertRaisesRegex(RuntimeError, 'clafer\\.\\*'):
                upgrade.verify_settings_preserved(user, before_user, workspace, before_workspace, 'clafer-edit')
            upgrade.write_json(user, {'clafer.compiler': 'claferc', 'editor.fontSize': 12, 'files.exclude': {'**/old': True}})
            with self.assertRaisesRegex(RuntimeError, 'editor\\.fontSize'):
                upgrade.verify_settings_preserved(user, before_user, workspace, before_workspace, 'pref-edit')
            user.write_bytes(before_user)
            workspace.write_bytes(before_workspace + b'\n')
            with self.assertRaisesRegex(RuntimeError, 'workspace settings'):
                upgrade.verify_settings_preserved(user, before_user, workspace, before_workspace, 'ws-edit')

    def test_launcher_command_uses_archive_launchers_on_unix_and_windows(self):
        bundle = Path('/opt/clafer tools')
        with patch.object(upgrade.os, 'name', 'posix'):
            self.assertEqual(upgrade.launcher_command(bundle, 'clafersg', ['--file', 'a.cfr']),
                             [str(bundle / 'clafersg'), '--file', 'a.cfr'])
        with patch.object(upgrade.os, 'name', 'nt'):
            self.assertEqual(upgrade.launcher_command(bundle, 'claferc', ['-m', 'choco', 'a.cfr']),
                             ['cmd.exe', '/d', '/c', 'call', str(bundle / 'claferc.cmd'), '-m', 'choco', 'a.cfr'])

    def test_no_editor_mode_does_not_require_vscode_or_call_host(self):
        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp); archive = root / 'candidate.tar.gz'; archive.write_bytes(b'broken')
            report = root / 'report.json'
            with patch.object(upgrade, 'verify_checkout', side_effect=AssertionError('Must not check VS Code')), \
                    patch.object(upgrade, 'host', side_effect=AssertionError('Must not launch')):
                with self.assertRaisesRegex(RuntimeError, 'checksum'):
                    upgrade.run(archive, '0' * 64, None, report, no_editor=True)
            data = json.loads(report.read_text())
            self.assertEqual(data['status'], 'failed')
            self.assertFalse(data['editor_checks_run'])
            self.assertIsNone(data['consumer'])
            with patch.object(upgrade, 'run') as run:
                upgrade.main(['--no-editor', '--archive', str(archive), '--sha256', '0' * 64, '--report', str(report)])
            run.assert_called_once_with(archive.resolve(), '0' * 64, None, report.resolve(), no_editor=True)
            with self.assertRaises(SystemExit) as raised:
                upgrade.main(['--archive', str(archive), '--sha256', '0' * 64, '--report', str(report)])
            self.assertEqual(raised.exception.code, 2)


if __name__ == '__main__': unittest.main()
