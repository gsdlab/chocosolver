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

    def test_compilation_success_cannot_replace_real_alloy_terminal_coverage(self):
        for stage in ('fresh', 'migrated', 'restarted'):
            with self.subTest(stage=stage):
                report = {'stage': stage, 'status': 'passed', 'checks': ['compiled']}
                with self.assertRaisesRegex(RuntimeError, 'Real Alloy terminal coverage missing'):
                    upgrade.verify_host_report(stage, report)
                report['alloy_terminal_checks_passed'] = True
                upgrade.verify_host_report(stage, report)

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


if __name__ == '__main__': unittest.main()
