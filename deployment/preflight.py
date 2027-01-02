#!/usr/bin/env python3
"""Read-only checks for a maintainer preparing a Java Clafer deployment."""
import argparse
import hashlib
import json
import os
from pathlib import Path, PurePosixPath
import re
import shutil
import subprocess
import sys

MAX_CONFIG_BYTES = 2 * 1024 * 1024
TOOLS = ('claferc', 'clafersg', 'clafer-ls')
JARS = (*[name + '.jar' for name in TOOLS], 'alloy6.2.0.jar', 'ecore2clafer.jar')
JSON_TOKENS = re.compile(r'("(?:\\.|[^"\\])*")|(/\*[\s\S]*?\*/|//[^\r\n]*)')
TRAILING_COMMA = re.compile(r'("(?:\\.|[^"\\])*")|,(?=\s*[}\]])')
RETIRED_MODE = re.compile(r'^(?:-[A-Za-z]*m=?|--mo(?:d(?:e)?)?=)(choco|alloyltl)$', re.I)


def jsonc(text):
    """Accept editor JSON comments/trailing commas without changing string values."""
    text = JSON_TOKENS.sub(lambda m: m[1] if m[1] else re.sub(r'[^\r\n]', ' ', m[2]), text)
    text = TRAILING_COMMA.sub(lambda m: m[1] or '', text)
    def unique(pairs):
        result = {}
        for key, value in pairs:
            if key in result:
                raise ValueError('Duplicate configuration key')
            result[key] = value
        return result
    return json.loads(text, object_pairs_hook=unique)


def read_config(path):
    with Path(path).open('rb') as source:
        data = source.read(MAX_CONFIG_BYTES + 1)
    if len(data) > MAX_CONFIG_BYTES:
        raise ValueError('Configuration exceeds the inspection size limit')
    return data.decode('utf-8-sig')


def basename(value):
    return value.replace('\\', '/').rsplit('/', 1)[-1].lower()


class Audit:
    def __init__(self, tools):
        self.tools = Path(tools).resolve()
        self.findings = []
        self.inputs = []
        self.runtime_checked = False

    def add(self, severity, code, source, location, message, action):
        self.findings.append(dict(severity=severity, code=code, source=str(source), location=location,
                                  message=message, action=action))

    def bundle(self):
        self.inputs.append(dict(kind='bundle', path=str(self.tools)))
        try:
            manifest = json.loads(read_config(self.tools / 'manifest.json'))
            files = manifest['files']
            if not isinstance(files, dict) or not files:
                raise ValueError('Missing manifest files')
            for name in JARS:
                if name not in files:
                    self.add('blocker', 'bundle-missing-tool', self.tools, name,
                             'The candidate does not contain a required Java tool.', 'Select a complete Java release bundle.')
            for name, expected in files.items():
                relative = PurePosixPath(name)
                if (not name or relative.is_absolute() or '..' in relative.parts or '\\' in name
                        or ':' in name or not isinstance(expected, str) or not re.fullmatch(r'[0-9a-f]{64}', expected)):
                    raise ValueError('Invalid manifest entry')
                file = self.tools.joinpath(*relative.parts)
                if not file.resolve().is_relative_to(self.tools) or file.is_symlink():
                    raise ValueError('Manifest file leaves the bundle or is a symlink')
                try:
                    with file.open('rb') as stream:
                        actual = hashlib.file_digest(stream, 'sha256').hexdigest()
                except OSError:
                    actual = None
                if actual != expected:
                    self.add('blocker', 'bundle-integrity', self.tools, name,
                             'A release file is missing or differs from its manifest.', 'Extract a verified candidate into a separate directory.')
            for tool in TOOLS:
                launcher = self.tools / (tool + ('.cmd' if os.name == 'nt' else ''))
                if launcher.name not in files:
                    self.add('blocker', 'bundle-missing-tool', self.tools, launcher.name,
                             'The candidate manifest does not cover the platform launcher.', 'Select a complete Java release bundle.')
                if not launcher.is_file() or (os.name != 'nt' and not os.access(launcher, os.X_OK)):
                    self.add('blocker', 'bundle-launcher', self.tools, launcher.name,
                             'A launcher is missing or not executable.', 'Preserve release archive permissions and keep all bundle files together.')
        except (OSError, ValueError, KeyError, TypeError):
            self.add('blocker', 'bundle-manifest', self.tools, 'manifest.json',
                     'The release manifest cannot be verified.', 'Select an extracted Java candidate with a valid manifest; do not overlay an old installation.')
        for name in ('clafer', 'clafer.exe', 'clafer.cmd', 'clafer.bat', 'claferIG', 'claferIG.exe'):
            if (self.tools / name).exists():
                self.add('review', 'legacy-bundle-tool', self.tools, name,
                         'A legacy tool is present alongside the candidate.', 'Keep any deliberately retained legacy tools in a separate installation and review their consumers.')

    def runtime(self, java=None, diagrams=False, probe=subprocess.run):
        self.runtime_checked = True
        executable = java or shutil.which('java')
        try:
            if not executable:
                raise ValueError('Missing Java')
            result = probe([str(executable), '-XshowSettings:properties', '-version'], capture_output=True,
                           text=True, timeout=20, check=False)
            output = result.stdout + result.stderr
            version = re.search(r'^\s*java\.specification\.version\s*=\s*(\d+)\s*$', output, re.M)
            bits = re.search(r'^\s*sun\.arch\.data\.model\s*=\s*(\d+)\s*$', output, re.M)
            if result.returncode or not version or int(version[1]) < 21 or not bits or bits[1] != '64':
                raise ValueError('Unsupported Java')
        except (OSError, ValueError, subprocess.SubprocessError):
            self.add('blocker', 'java-runtime', 'runtime', 'java', 'A working 64-bit Java 21+ runtime was not confirmed.',
                     'Select Java 21+ in the service/editor environment, then repeat the check there.')
        if diagrams:
            dot = shutil.which('dot')
            try:
                if not dot:
                    raise ValueError('Missing Graphviz')
                result = probe([dot, '-V'], capture_output=True, text=True, timeout=20, check=False)
                if result.returncode or 'graphviz' not in (result.stdout + result.stderr).lower():
                    raise ValueError('Invalid Graphviz')
            except (OSError, ValueError, subprocess.SubprocessError):
                self.add('blocker', 'graphviz-runtime', 'runtime', 'dot', 'Graphviz could not be confirmed.',
                         'Install Graphviz on the service/editor PATH for diagrams and graph validation.')

    def compiler(self, value, source, location, wiki=False, editor=False):
        if value is None:
            self.add('review', 'implicit-compiler', source, location, 'Compiler selection relies on consumer defaults.',
                     'Install the reviewed consumer migration and explicitly select claferc for a reproducible deployment.')
            return
        if not isinstance(value, str) or not value:
            self.add('blocker', 'invalid-compiler', source, location, 'Compiler selection is not a nonempty string.', 'Set the compiler to claferc.')
            return
        if editor and value not in ('claferc', 'clafer'):
            self.add('blocker', 'editor-compiler', source, location, 'The editor compiler selector must be claferc or clafer.',
                     'Set the compiler to claferc and put the bundle directory in the separate tools-path setting.')
            return
        name = basename(value)
        if name in ('clafer', 'clafer.exe', 'clafer.cmd', 'clafer.bat'):
            self.add('blocker', 'legacy-compiler', source, location, 'This setting selects the Haskell compiler.',
                     'After installing the migrated consumer, select claferc from the checked Java bundle.')
        elif name == 'claferc.jar' and wiki:
            self.add('blocker', 'wiki-jar', source, location, 'CLAFERC expects an executable, not a JAR.', 'Set CLAFERC to the absolute claferc launcher path.')
        elif name not in ('claferc', 'claferc.cmd', 'claferc.exe', 'claferc.bat', 'claferc.jar'):
            self.add('review', 'custom-compiler', source, location, 'A custom command or wrapper needs inspection.',
                     'Confirm that the wrapper invokes the checked Java compiler; this utility never executes configured commands.')
        elif '/' in value or '\\' in value:
            before = len(self.findings)
            self.tools_path(str(Path(value).parent), source, location, allow_home=False)
            if len(self.findings) == before:
                target = self.tools / Path(value).name
                if not target.is_file() or (wiki and os.name != 'nt' and not os.access(target, os.X_OK)):
                    self.add('blocker', 'missing-compiler', source, location,
                             'The configured compiler file is missing or not executable in the checked bundle.',
                             'Select an existing claferc launcher or JAR inside the checked Java bundle.')
        elif wiki:
            self.add('review', 'wiki-path', source, location, 'The wiki compiler depends on the service PATH.',
                     'Set CLAFERC to the absolute launcher path in the checked Java bundle.')

    def tools_path(self, value, source, location, allow_home=True):
        if value is None or value == '':
            self.add('review', 'implicit-tools', source, location, 'Tool selection depends on the process PATH.',
                     'Set the editor tools directory to the checked bundle; verify service PATH separately.')
        elif not isinstance(value, str):
            self.add('blocker', 'invalid-tools', source, location, 'The tools directory must be a string.', 'Select the checked Java bundle directory.')
        else:
            try:
                candidate = Path(value).expanduser() if allow_home else Path(value)
                resolved = candidate.resolve() if candidate.is_absolute() else None
            except (OSError, RuntimeError, ValueError):
                resolved = None
            if resolved is None or '$' in value or '%' in value or resolved != self.tools:
                self.add('review', 'different-tools', source, location, 'This path does not identify the bundle checked in this environment.',
                         'Resolve the path in the target user/service environment and select the intended candidate explicitly.')

    def arguments(self, args, source, location):
        if not isinstance(args, list) or any(not isinstance(a, str) for a in args):
            self.add('blocker', 'invalid-arguments', source, location, 'Compiler arguments must be an array of strings.', 'Preserve unrelated settings and use the migrated consumer argument format.')
            return
        for i, arg in enumerate(args):
            mode = RETIRED_MODE.fullmatch(arg)
            if re.fullmatch(r'-[A-Za-z]*m|--mo(?:d(?:e)?)?', arg, re.I) and i + 1 < len(args):
                retired = args[i + 1].lower() in ('choco', 'alloyltl')
            else:
                retired = bool(mode)
            if retired:
                self.add('blocker', 'retired-output', source, f'{location}[{i}]', 'The compiler arguments request a retired output mode.',
                         'Remove Choco-solver JavaScript export and solve .cfr directly with clafersg; replace AlloyLtl with alloy. Preserve existing .js input files.')
            if arg.split('=', 1)[0] == '--haskell-frontend':
                self.add('blocker', 'retired-frontend', source, f'{location}[{i}]', 'The solver arguments explicitly select Haskell.', 'Remove --haskell-frontend and use the native Java frontend.')

    def config(self, kind, path):
        source = str(Path(path).resolve())
        self.inputs.append(dict(kind=kind, path=source))
        try:
            data = jsonc(read_config(path))
            if not isinstance(data, dict):
                raise ValueError('Expected an object')
        except (OSError, ValueError):
            self.add('blocker', 'unreadable-config', source, '', 'The selected configuration could not be parsed unambiguously.',
                     'Supply a readable UTF-8 JSON/JSONC object without duplicate keys; no file was changed.')
            return
        if kind == 'vscode':
            found = False
            def settings(obj, prefix):
                nonlocal found
                # Each file/layer is inspected independently; VS Code resolves precedence at runtime.
                if any(k.startswith('clafer.') for k in obj):
                    found = True
                    self.compiler(obj.get('clafer.compiler'), source, prefix + 'clafer.compiler', editor=True)
                    self.tools_path(obj.get('clafer.toolsPath'), source, prefix + 'clafer.toolsPath')
                    if 'clafer.arguments' in obj:
                        self.arguments(obj['clafer.arguments'], source, prefix + 'clafer.arguments')
                for key, value in obj.items():
                    if (key == 'settings' or key.startswith('[')) and isinstance(value, dict):
                        settings(value, prefix + key + '.')
            settings(data, '')
            if not found:
                prefix = 'settings.' if isinstance(data.get('settings'), dict) else ''
                self.compiler(None, source, prefix + 'clafer.compiler', editor=True)
                self.tools_path(None, source, prefix + 'clafer.toolsPath')
        elif kind == 'sublime':
            self.compiler(data.get('compiler'), source, 'compiler', editor=True)
            self.tools_path(data.get('tools_path'), source, 'tools_path')
            if 'clafer_args' in data:
                self.arguments(data['clafer_args'], source, 'clafer_args')
        elif kind == 'web':
            self.compiler(data.get('compiler'), source, 'compiler')
            if isinstance(data.get('compiler'), str) and basename(data['compiler']) == data['compiler'].lower():
                self.add('review', 'web-service-path', source, 'compiler', 'Web compiler lookup uses the server process environment.',
                         'Set the compiler to the absolute claferc.jar path or verify the restarted service PATH selects this bundle.')
        elif kind == 'backends':
            entries = data.get('backends')
            if not isinstance(entries, list) or any(not isinstance(entry, dict) for entry in entries):
                self.add('blocker', 'invalid-backends', source, 'backends', 'Expected a backend array.', 'Supply the application Server/Backends/backends.json file.')
                return
            for i, entry in enumerate(entries):
                location = f'backends[{i}]'
                tool_name = basename(str(entry.get('tool', '')))
                if tool_name in ('claferig', 'claferig.exe', 'claferig.cmd', 'claferig.bat'):
                    self.add('review', 'legacy-claferig', source, location + '.tool', 'This backend retains claferIG and its Haskell compiler library dependency.',
                             'Michał should explicitly retain a separate legacy installation or disable/migrate this backend. Do not substitute static Alloy with another solver silently.')
                elif tool_name in ('clafer', 'clafer.exe', 'clafer.cmd', 'clafer.bat'):
                    self.add('blocker', 'legacy-compiler', source, location + '.tool', 'This backend selects the Haskell compiler.',
                             'After installing the migrated consumer, select the reviewed Java tool.')
                if entry.get('accepted_format') == 'choco':
                    self.add('blocker', 'export-consumer', source, location + '.accepted_format', 'This backend consumes generated Choco-solver JavaScript.',
                             'Install the reviewed source-input consumer migration before removing the exporter.')
                if 'tool_args' in entry:
                    self.arguments(entry['tool_args'], source, location + '.tool_args')

    def deployment_file(self, path):
        source = str(Path(path).resolve())
        self.inputs.append(dict(kind='deployment-file', path=source))
        try:
            text = read_config(path)
        except (OSError, ValueError):
            self.add('blocker', 'unreadable-deployment', source, '', 'The selected deployment file could not be read.', 'Supply an explicit readable UTF-8 file.')
            return
        patterns = (
            ('legacy-command', r'(?<![\w.-])clafer(?:\.(?:exe|cmd|bat))?(?![\w.-])', 'Check this legacy compiler reference and replace active invocations with the reviewed Java tool.'),
            ('legacy-claferig', r'(?<![\w.-])claferIG(?:\.exe)?(?![\w.-])', 'Decide whether to retain this claferIG dependency in a separate legacy installation.'),
            ('retired-output', r'(?:-m|--mo(?:d(?:e)?)?)(?:\s|[="\x27,])+["\x27]?(?:choco|alloyltl)\b', 'Remove export requests after migrating their consumers; native Alloy output uses -m alloy.'),
            ('retired-frontend', r'--haskell-frontend\b', 'Remove explicit Haskell frontend selection after installing the native tools.'),
        )
        for number, line in enumerate(text.splitlines(), 1):
            if line.lstrip().startswith(('#', '//')):
                continue
            for code, pattern, action in patterns:
                if re.search(pattern, line, re.I):
                    self.add('review', code, source, f'line {number}', 'A deployment reference needs maintainer inspection.', action)
        self.add('review', 'deployment-static-only', source, '', 'Script/template inspection cannot resolve includes, variables, containers or the live service environment.',
                 'Review generated commands and included files in Michał\'s deployment; run preflight inside the selected target environment. No scripts were executed.')

    def report(self):
        actionable = any(f['severity'] in ('blocker', 'review') for f in self.findings)
        return dict(version=1, status='action-required' if actionable else 'inspection-complete',
                    deployment_retirement_declared=False, runtime_checked=self.runtime_checked,
                    inputs=self.inputs, findings=self.findings,
                    scope='Only selected files and the current runtime; configuration layers are reported independently. '
                          'This does not prove consumer migration, solver-native-library support, private deployment readiness or release authenticity.')


def parser():
    result = argparse.ArgumentParser(description=__doc__)
    result.add_argument('--tools', required=True, type=Path, help='Extracted Java candidate bundle (never modified)')
    for name in ('vscode', 'sublime', 'web', 'backends', 'deployment-file'):
        result.add_argument('--' + name, action='append', default=[], type=Path, help='Explicit configuration file; repeat for each selected file/layer')
    result.add_argument('--wiki-compiler', help='The CLAFERC value from the target service; never executed')
    result.add_argument('--check-runtime', action='store_true', help='Probe only Java properties and optional Graphviz version in this environment')
    result.add_argument('--java', help='Explicit Java executable for --check-runtime')
    result.add_argument('--require-diagrams', action='store_true', help='Require Graphviz when checking runtime')
    result.add_argument('--format', choices=('text', 'json'), default='text')
    return result


def main(argv=None):
    cli = parser(); args = cli.parse_args(argv)
    if (args.java or args.require_diagrams) and not args.check_runtime:
        cli.error('--java and --require-diagrams require --check-runtime')
    audit = Audit(args.tools); audit.bundle()
    for kind in ('vscode', 'sublime', 'web', 'backends'):
        for path in getattr(args, kind):
            audit.config(kind, path)
    for path in args.deployment_file:
        audit.deployment_file(path)
    if args.wiki_compiler is not None:
        audit.inputs.append(dict(kind='wiki', path='CLAFERC'))
        audit.compiler(args.wiki_compiler, 'wiki environment', 'CLAFERC', wiki=True)
    if args.check_runtime:
        audit.runtime(args.java, args.require_diagrams)
    else:
        audit.add('review', 'runtime-unchecked', 'runtime', '', 'Java and Graphviz were not probed.', 'Run with --check-runtime in the target user/service environment; add --require-diagrams where used.')
    report = audit.report()
    if args.format == 'json':
        print(json.dumps(report, indent=2, ensure_ascii=True))
    else:
        print('Clafer deployment preflight: ' + report['status'])
        for finding in report['findings']:
            print(f"[{finding['severity']}] {finding['source']} {finding['location']}: {finding['message']}\n  Next: {finding['action']}")
        print(report['scope'])
        print('Deployment migration and retirement remain a maintainer action. No selected files were changed.')
    return 1 if report['status'] == 'action-required' else 0


if __name__ == '__main__':
    sys.exit(main())
