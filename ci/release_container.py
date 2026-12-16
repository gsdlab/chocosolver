"""Check the assembled Java image with networking disabled and no host tools mounted."""
import argparse
from pathlib import Path
import subprocess
import tempfile

from release import ECORE
from retirement import require


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('image')
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix='clafer container ') as temporary:
        work = Path(temporary)
        # The image's unprivileged UID needs to write generated artifacts in this temporary mount.
        work.chmod(0o777)
        (work / 'model.cfr').write_text('//# GRAPH\nA\n', encoding='utf-8')
        (work / 'temporal.cfr').write_text('A ?\n[ G F A ]\n', encoding='utf-8')
        (work / 'person.ecore').write_text(ECORE, encoding='utf-8')
        def run(command, expected=(), status=0):
            result = subprocess.run(['docker', 'run', '--rm', '--network=none', '--cap-drop=ALL',
                                     '--security-opt=no-new-privileges', '-v', str(work) + ':/data',
                                     args.image] + command, capture_output=True, text=True, timeout=180)
            output = result.stdout + result.stderr
            require(result.returncode == status and all(text in output for text in expected),
                    'Java runtime image check failed\n' + output)
            return result
        run(['sh', '-ec', 'test "$(id -u)" = 10001; for tool in clafer claferIG ghc cabal stack mvn node python3; do '
             'if command -v "$tool"; then exit 1; fi; done; java -version'], ('version "21.',))
        for tool in ('claferc', 'clafersg', 'clafer-ls'):
            run([tool, '--version'], (tool + ' v',))
        for backend in ('choco', 'alloy', 'z3'):
            run(['clafersg', '--backend', backend, '--file', 'model.cfr', '-n', '1'], ('Generated 1 instance(s)',))
        run(['clafersg', '--backend', 'alloy', '--file', 'temporal.cfr', '-n', '1'], ('Generated 1 trace(s)',))
        run(['claferc', '-m', 'html', '--self-contained', '--add-comments', '--add-graph', 'model.cfr'])
        require('<svg' in (work / 'model.html').read_text(encoding='utf-8'), 'Container did not render the model diagram')
        run(['claferc', '-m', 'alloy', '--validate', '--tooldir=/opt/clafer', 'model.cfr'])
        run(['claferc', '-e', '--tooldir=/opt/clafer', 'person.ecore'], ('abstract Person',))
        (work / 'invalid.cfr').write_text('A : Missing\n', encoding='utf-8')
        run(['claferc', '-m', 'clafer', 'invalid.cfr'], ('Missing',), status=1)
    print('Java runtime image passed offline compiler, solver and bundled-tool checks')


if __name__ == '__main__':
    main()
