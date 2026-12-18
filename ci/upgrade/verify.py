#!/usr/bin/env python3
"""Accept a simulated maintainer-led upgrade; never inspect or change a real profile."""
import argparse
import copy
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
import time

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
sys.path.insert(0, str(ROOT / 'ci'))
sys.path.insert(0, str(ROOT / 'deployment'))
from release import digest, extract, verify_bundle_unchanged
from retirement import Suite, require
from preflight import Audit, jsonc

NATIVE = ['-m', 'alloy', '-m', 'clafer', '-m', 'html', '--self-contained']
VALID = '//# OPTIONS --import=library.cfr\n// résumé\nA : Base\n'
JAVASCRIPT = "Saved=Clafer('Saved').withCard(1,1);\n"


def write_json(path, data):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(data, indent=2) + '\n', encoding='utf-8', newline='\n')


def snapshot(directory):
    return {p.relative_to(directory).as_posix(): digest(p) for p in directory.rglob('*') if p.is_file()}


def cleanup_tree(path):
    for attempt in range(10):
        try:
            shutil.rmtree(path)
            return
        except FileNotFoundError:
            return
        except OSError:
            if attempt == 9:
                raise
            time.sleep(0.2)


def change_selected_settings(path, updates):
    """Test-fixture edit simulating the maintainer's reviewed changes, not a migration API."""
    before = jsonc(path.read_text(encoding='utf-8'))
    after = copy.deepcopy(before); after.update(updates)
    require({k:v for k,v in after.items() if k not in updates} == {k:v for k,v in before.items() if k not in updates},
            'Fixture edit changed unrelated settings')
    write_json(path, after)


def launcher_command(bundle, tool, arguments):
    """Build an argv list invoking an archive launcher so it owns JVM options and native paths."""
    executable = str(bundle / (tool + ('.cmd' if os.name == 'nt' else '')))
    if os.name == 'nt':
        # On Windows, cmd /d /c call avoids CreateProcessW stripping outer quotes when paths contain spaces.
        return ['cmd.exe', '/d', '/c', 'call', executable, *arguments]
    return [executable, *arguments]


def check_preflight(bundle, user, workspace, java, expected):
    audit = Audit(bundle); audit.bundle(); audit.config('vscode', user); audit.config('vscode', workspace)
    audit.runtime(java=java)
    codes = {f['code'] for f in audit.findings}
    require(codes == expected, 'Unexpected upgrade preflight findings: ' + repr(sorted(codes)))
    require(not audit.report()['deployment_retirement_declared'], 'Preflight must not claim deployment cutover')
    return sorted(codes)


def run(archive, sha256, report_path):
    report = dict(version=1, status='failed', archive_sha256=sha256, deployment_migrated=False,
                  scope='simulated-upgrade-with-persisted-settings')
    report_path.parent.mkdir(parents=True, exist_ok=True)
    try:
        require(bool(re.fullmatch(r'[0-9a-f]{64}', sha256)) and digest(archive) == sha256, 'Candidate checksum mismatch')
        temporary = Path(tempfile.mkdtemp(prefix='clafer upg '))
        try:
            directory = temporary.resolve()
            bundle, manifest = extract(archive, directory / 'candidate installation')
            checks = directory / 'checks'; checks.mkdir()
            suite = Suite(ROOT, checks, installed=bundle)
            suite.detector_control(); suite.attempts.unlink()
            legacy = directory / 'old tools'; legacy.mkdir()
            for name in ('clafer', 'claferc', 'clafersg'):
                target = legacy / (name + ('.cmd' if os.name == 'nt' else ''))
                shutil.copyfile(suite.trap, target); target.chmod(0o755)
            (legacy / 'release.txt').write_text('Historical installation retained by the maintainer.\n',
                                                encoding='utf-8', newline='\n')
            old_installation = snapshot(legacy)
            path_entries = [str(legacy), str(suite.shim), str(Path(suite.java).parent), suite.env.get('PATH', '')]
            env = {**suite.env, 'PATH': os.pathsep.join(entry for entry in path_entries if entry)}
            workspace = directory / 'existing workspace'; workspace.mkdir()
            user_data = directory / 'user profile'
            user = user_data / 'User/settings.json'
            settings = workspace / '.vscode/settings.json'
            write_json(user, {'clafer.compiler': 'clafer', 'clafer.toolsPath': str(legacy),
                             'clafer.arguments': ['-m', 'choco'], 'clafer.languageServer': False,
                             'clafer.compileOnSave': False, 'editor.fontSize': 17,
                             'files.exclude': {'**/historical-output': True},
                             'security.workspace.trust.enabled': False, 'extensions.autoUpdate': False,
                             'update.mode': 'none', 'telemetry.telemetryLevel': 'off'})
            write_json(settings, {'clafer.arguments': ['-m', 'choco', '-m', 'html'],
                                  'editor.tabSize': 3, 'files.trimTrailingWhitespace': False})
            (workspace / 'model.cfr').write_text(VALID, encoding='utf-8', newline='\n')
            (workspace / 'library.cfr').write_text('abstract Base\n  child ?\n', encoding='utf-8', newline='\n')
            (workspace / 'model.js').write_text(JAVASCRIPT, encoding='utf-8', newline='\n')
            for suffix in ('als', 'html', 'des.cfr'):
                (workspace / ('model.' + suffix)).write_text('previous artifact\n', encoding='utf-8', newline='\n')
            report['initial_preflight'] = check_preflight(bundle, user, settings, suite.java,
                {'legacy-compiler', 'different-tools', 'retired-output', 'implicit-compiler', 'implicit-tools'})
            # Deliberate fixture edits represent the owner's action; no automatic migration is implemented.
            change_selected_settings(user, {'clafer.compiler':'claferc', 'clafer.toolsPath':str(bundle), 'clafer.arguments':NATIVE})
            partial = check_preflight(bundle, user, settings, suite.java,
                                     {'retired-output', 'implicit-compiler', 'implicit-tools'})
            report['partial_preflight'] = partial
            before_outputs = {p.name:p.read_bytes() for p in workspace.iterdir() if p.is_file()}
            for tool, arguments in (
                ('claferc', [*jsonc(settings.read_text(encoding='utf-8'))['clafer.arguments'], 'model.cfr']),
                ('clafersg', ['--haskell-frontend', '--file', 'model.cfr', '--output', 'result.txt'])):
                result = subprocess.run(launcher_command(bundle, tool, arguments), cwd=workspace,
                                        env=env, capture_output=True, text=True, encoding='utf-8', timeout=45)
                require(result.returncode == 1 and 'retired' in result.stdout + result.stderr, 'Persisted retired request was not rejected natively')
                require(before_outputs == {p.name:p.read_bytes() for p in workspace.iterdir() if p.is_file()},
                        'Retired request altered previous outputs or source')
            report['retired_requests_preserve_outputs'] = True
            # Explicitly update the overriding layer too. Other workspace preferences remain intact.
            change_selected_settings(settings, {'clafer.arguments':NATIVE, 'clafer.compiler':'claferc', 'clafer.toolsPath':str(bundle)})
            report['final_preflight'] = check_preflight(bundle, user, settings, suite.java, set())
            for filename, witness in (('model.cfr', 'A'), ('model.js', 'Saved')):
                result = subprocess.run(launcher_command(bundle, 'clafersg', ['--file', filename, '-n', '1']),
                                        cwd=workspace, env=env, capture_output=True, text=True, encoding='utf-8', timeout=60)
                require(result.returncode == 0 and witness in result.stdout and 'Generated 1 instance(s)' in result.stdout,
                        'Upgraded solver cannot read the retained input: ' + filename + '\n' + result.stdout + result.stderr)
            require((workspace / 'model.js').read_bytes() == JAVASCRIPT.encode('utf-8'), 'Upgrade changed retained JavaScript input')
            require((workspace / 'library.cfr').read_bytes() == b'abstract Base\n  child ?\n', 'Upgrade changed retained library input')
            require(snapshot(legacy) == old_installation, 'Upgrade touched the separate legacy installation')
            require(not suite.attempts.exists(), 'Upgrade invoked a legacy tool')
            verify_bundle_unchanged(bundle, manifest)
            require(digest(archive) == sha256, 'Upgrade changed the candidate archive')
            report['existing_inputs_and_legacy_installation_preserved'] = True
        finally:
            cleanup_tree(temporary)
        report['status'] = 'passed'
    except Exception as error:
        report['error'] = str(error)
        raise
    finally:
        write_json(report_path, report)
    print('Persisted-settings upgrade acceptance passed')


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--archive', type=Path, required=True)
    parser.add_argument('--sha256', required=True)
    parser.add_argument('--report', type=Path, required=True)
    args = parser.parse_args(argv)
    run(args.archive.resolve(), args.sha256, args.report.resolve())


if __name__ == '__main__': main()
