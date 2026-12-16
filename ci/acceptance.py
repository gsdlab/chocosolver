"""Run all release consumers against one checksummed, extracted Java archive.

Gitit is still a Haskell host. Each runtime suite blocks the Haskell Clafer compiler.
Passing this gate covers the selected native workflows, not legacy claferIG or private deployment migration.
"""
import argparse
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile

from installation.fetch import fetch
from installation.verify import isolated_environment, language_server, verify_consumers
from release import digest, extract, launchers, bundled_tools
from retirement import Suite, require

ROOT = Path(__file__).resolve().parents[1]
MANIFEST = ROOT / 'ci/acceptance/consumers.json'
APPS = ('ClaferIDE', 'ClaferConfigurator', 'ClaferMooVisualizer')
COMPONENTS = ('installation', 'clafer-vscode', *APPS, 'ClaferToolsST', 'claferwiki')
INSTALLATION = ('clafer-vscode', 'ClaferToolsUICommonPlatform', *APPS)


def pins():
    manifest = json.loads(MANIFEST.read_text(encoding='utf-8'))
    require(set(manifest) == {*INSTALLATION, 'ClaferToolsST', 'claferwiki'}, 'Incomplete acceptance consumer manifest')
    for name, source in manifest.items():
        require(re.fullmatch(r'[0-9a-f]{40}', source['revision']), 'Consumer revision must be immutable: ' + name)
        require(re.fullmatch(r'[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+', source['repository']), 'Invalid repository: ' + name)
    return manifest


def verify_checkout(directory, revision):
    actual = subprocess.check_output(['git', '-C', str(directory), 'rev-parse', 'HEAD'], text=True).strip()
    require(actual == revision, 'Unexpected consumer revision: ' + directory.name)
    require(not subprocess.check_output(['git', '-C', str(directory), 'status', '--porcelain', '--untracked-files=no']),
            'Modified consumer sources: ' + directory.name)


def verify_consumers_tree(consumers, manifest):
    for name, source in manifest.items():
        verify_checkout(consumers / name, source['revision'])
    common = manifest['ClaferToolsUICommonPlatform']['revision']
    for app in APPS:
        verify_checkout(consumers / app / 'Server/commons', common)


def verify_bundle_unchanged(bundle, bundle_manifest):
    expected_files = set(bundle_manifest['files']) | {'manifest.json'}
    actual = {p.relative_to(bundle).as_posix() for p in bundle.rglob('*') if p.is_file()}
    require(actual == expected_files,
            f'Consumer altered release bundle contents (extra={sorted(actual - expected_files)}, '
            f'missing={sorted(expected_files - actual)})')
    require(json.loads((bundle / 'manifest.json').read_text(encoding='utf-8')) == bundle_manifest,
            'Consumer modified release manifest')
    for name, expected_file in bundle_manifest['files'].items():
        require(digest(bundle / name) == expected_file, 'Consumer modified release file: ' + name)


def verify_unittest_log(text):
    require(re.search(r'^Ran [1-9]\d* tests? in ', text, re.MULTILINE), 'Sublime integration ran no tests')
    require(not re.search(r'\bskipped\b', text, re.IGNORECASE), 'Sublime integration was skipped')


def verify_node_test_log(text):
    require(re.search(r'^\s*(?:ℹ|#)\s*tests\s+[1-9]\d*\b', text, re.MULTILINE), 'VS Code command check ran no tests')
    for field in ('fail', 'cancelled', 'skipped'):
        require(re.search(rf'^\s*(?:ℹ|#)\s*{field}\s+0\b', text, re.MULTILINE),
                f'VS Code command check reported non-zero {field} count')


def verify_vscode_reports(directory):
    results = directory / 'test-results/extension-host'
    for profile in ('compiler', 'language-server'):
        path = results / (profile + '.json')
        require(path.is_file(), 'Missing VS Code extension-host report: ' + profile)
        report = json.loads(path.read_text(encoding='utf-8'))
        require(report.get('profile') == profile and report.get('status') == 'passed' and bool(report.get('checks')),
                'VS Code extension-host profile did not pass: ' + profile)


def prepare(directory):
    manifest = pins()
    fetch(directory, manifest)
    common = directory / 'ClaferToolsUICommonPlatform'
    for app in APPS:
        subprocess.run(['git', '-C', str(directory / app), '-c', 'protocol.file.allow=always',
                        '-c', 'submodule.Server/commons.url=' + str(common),
                        'submodule', 'update', '--init'], check=True)
        verify_checkout(directory / app / 'Server/commons', manifest['ClaferToolsUICommonPlatform']['revision'])


def command(args, cwd, env, log):
    with log.open('w', encoding='utf-8') as output:
        result = subprocess.run(args, cwd=cwd, env=env, stdout=output, stderr=subprocess.STDOUT, timeout=600)
    if result.returncode != 0:
        tail = '\n'.join(log.read_text(encoding='utf-8', errors='replace').splitlines()[-80:])
        if tail:
            print(tail, file=sys.stderr, flush=True)
    require(result.returncode == 0, 'Acceptance check failed: ' + log.stem)


def run(component, archive, expected, consumers, report_path):
    manifest = pins()
    report = {'version': 1, 'component': component, 'status': 'failed', 'archive_sha256': expected,
              'consumers': manifest, 'scope': 'native-release-workflows'}
    report_path.parent.mkdir(parents=True, exist_ok=True)
    try:
        require(re.fullmatch(r'[0-9a-f]{64}', expected), 'Expected archive SHA-256 is required')
        require(digest(archive) == expected, 'Acceptance archive checksum mismatch')
        verify_consumers_tree(consumers, manifest)
        with tempfile.TemporaryDirectory(prefix='clafer acceptance with spaces ') as temporary:
            directory = Path(temporary).resolve()
            bundle, bundle_manifest = extract(archive, directory / 'extracted')
            report['bundle_manifest'] = bundle_manifest
            env = {**os.environ, 'CLAFER_TOOLS': str(bundle), 'CLAFER_TEST_BUNDLE': str(bundle),
                   'CLAFER_TEST_SOLVER': str(bundle / 'clafersg.jar')}
            log = report_path.with_suffix('.log')
            if component == 'installation':
                checks = directory / 'checks'; checks.mkdir()
                suite = Suite(ROOT, checks, installed=bundle)
                isolated_environment(suite)
                suite.detector_control(); suite.attempts.unlink()
                launchers(suite, bundle_manifest['version'])
                suite.native(); bundled_tools(suite); language_server(suite)
                remaining = suite.inventory()
                require(not remaining, 'Compiler retirement still has fallback dependencies')
                report['remaining_fallbacks'] = remaining
                report['compiler_retirement_checks_passed'] = True
                report['alloy_retirement_checks_passed'] = True
                verify_consumers(suite, consumers, {name: manifest[name] for name in INSTALLATION})
                require(not suite.attempts.exists(), 'Installation invoked a retired tool')
                report['cases'] = suite.results
            elif component in APPS:
                command(['npm', 'run', 'test:smoke'], consumers / component / 'Server', env, log)
            elif component == 'clafer-vscode':
                commands_log = report_path.with_suffix('.commands.log')
                command(['node', '--test', 'test/compiler.mjs'], consumers / component, env, commands_log)
                verify_node_test_log(commands_log.read_text(encoding='utf-8'))
                command(['xvfb-run', '-a', 'npm', 'run', 'test:host'], consumers / component, env, log)
                verify_vscode_reports(consumers / component)
                upgrade_report = directory / 'editor upgrade/result.json'
                command([sys.executable, str(ROOT / 'ci/upgrade/verify.py'), '--archive', str(archive),
                         '--sha256', expected, '--vscode', str(consumers / component),
                         '--report', str(upgrade_report)], ROOT, env, report_path.with_suffix('.upgrade.log'))
                upgrade = json.loads(upgrade_report.read_text(encoding='utf-8'))
                require(upgrade.get('status') == 'passed' and upgrade.get('archive_sha256') == expected,
                        'Editor upgrade did not pass for the candidate archive')
                stages = upgrade.get('stages', [])
                require(sorted(s.get('stage', '') for s in stages) == sorted(('fresh', 'legacy', 'partial', 'migrated', 'restarted'))
                        and all(s.get('status') == 'passed' for s in stages),
                        'Editor upgrade stages are missing or failed')
                for stage in ('fresh', 'migrated', 'restarted'):
                    matched = [s for s in stages if s.get('stage') == stage]
                    require(len(matched) == 1 and matched[0].get('alloy_terminal_checks_passed') is True,
                            'Real Alloy terminal stage is missing: ' + stage)
                report['alloy_terminal_upgrade_checks_passed'] = True
            elif component == 'ClaferToolsST':
                command([sys.executable, '-m', 'unittest', 'discover', '-s', 'tests', '-v'], consumers / component, env, log)
                verify_unittest_log(log.read_text(encoding='utf-8'))
            elif component == 'claferwiki':
                command(['stack', '--system-ghc', 'exec', '--', 'npm', 'run', 'test:smoke'], consumers / component, env, log)
            else:
                raise ValueError('Unknown acceptance component')
            # A consumer must not replace, add or rewrite any file in the bundle it was given.
            verify_bundle_unchanged(bundle, bundle_manifest)
            require(digest(archive) == expected, 'Release archive changed during acceptance')
        verify_consumers_tree(consumers, manifest)
        report['status'] = 'passed'
    except Exception as error:
        report['error'] = str(error)
        raise
    finally:
        report_path.write_text(json.dumps(report, indent=2) + '\n', encoding='utf-8')


def aggregate(directory, expected, output):
    require(re.fullmatch(r'[0-9a-f]{64}', expected), 'Expected archive SHA-256 is required')
    manifest = pins()
    reports = [json.loads(path.read_text(encoding='utf-8')) for path in directory.rglob('*.json')]
    require(sorted(r.get('component', '') for r in reports) == sorted(COMPONENTS),
            'Acceptance reports are missing, duplicated or unexpected')
    for report in reports:
        require(report.get('version') == 1 and report.get('status') == 'passed', 'A required acceptance check failed')
        require(report.get('archive_sha256') == expected, 'Components tested different release archives')
        require(report.get('consumers') == manifest, 'Components tested different consumer revisions')
        require(report.get('scope') == 'native-release-workflows', 'Unexpected acceptance scope')
        bundle_manifest = report.get('bundle_manifest')
        require(isinstance(bundle_manifest, dict) and bool(bundle_manifest.get('files'))
                and bundle_manifest == reports[0].get('bundle_manifest'),
                'Components tested different bundle contents')
    installation = next(r for r in reports if r['component'] == 'installation')
    require(installation.get('compiler_retirement_checks_passed') is True
            and installation.get('remaining_fallbacks') == [], 'Strict compiler retirement checks are missing or incomplete')
    require(installation.get('alloy_retirement_checks_passed') is True, 'Packaged Alloy retirement checks are missing')
    editor = next(r for r in reports if r['component'] == 'clafer-vscode')
    require(editor.get('alloy_terminal_upgrade_checks_passed') is True, 'Real Alloy terminal and upgrade checks are missing')
    result = {'version': 1, 'native_release_accepted': True, 'compiler_retirement_ready': True,
              'haskell_retirement_declared': False,
              'archive_sha256': expected, 'consumers': manifest, 'components': list(COMPONENTS),
              'remaining_scope': 'Private deployment cutover'}
    output.parent.mkdir(parents=True, exist_ok=True)
    output.write_text(json.dumps(result, indent=2) + '\n', encoding='utf-8')
    print('Combined native release acceptance passed')


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    actions = parser.add_subparsers(dest='action', required=True)
    setup = actions.add_parser('prepare'); setup.add_argument('--consumers', type=Path, required=True)
    check = actions.add_parser('run')
    check.add_argument('--component', choices=COMPONENTS, required=True)
    check.add_argument('--archive', type=Path, required=True)
    check.add_argument('--sha256', required=True)
    check.add_argument('--consumers', type=Path, required=True)
    check.add_argument('--report', type=Path, required=True)
    finish = actions.add_parser('aggregate')
    finish.add_argument('--reports', type=Path, required=True)
    finish.add_argument('--sha256', required=True)
    finish.add_argument('--output', type=Path, required=True)
    args = parser.parse_args()
    if args.action == 'prepare': prepare(args.consumers.resolve())
    elif args.action == 'run': run(args.component, args.archive.resolve(), args.sha256, args.consumers.resolve(), args.report.resolve())
    else: aggregate(args.reports.resolve(), args.sha256, args.output.resolve())


if __name__ == '__main__':
    main()
