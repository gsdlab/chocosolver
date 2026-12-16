"""Fetch immutable consumer revisions for installation integration checks."""
import json
from pathlib import Path
import subprocess
import sys


def fetch(destination, manifest=None):
    manifest = manifest if manifest is not None else json.loads(Path(__file__).with_name('consumers.json').read_text())
    destination.mkdir(parents=True, exist_ok=True)
    for name, source in manifest.items():
        target = destination / name
        if target.exists():
            raise RuntimeError('Fetch into a new directory: ' + str(target))
        subprocess.run(['git', 'init', '--quiet', str(target)], check=True)
        subprocess.run(['git', '-C', str(target), 'config', 'core.autocrlf', 'false'], check=True)
        subprocess.run(['git', '-C', str(target), 'fetch', '--quiet', '--depth=1',
                        'https://github.com/' + source['repository'] + '.git', source['revision']], check=True)
        subprocess.run(['git', '-C', str(target), 'checkout', '--quiet', '--detach', 'FETCH_HEAD'], check=True)
        actual = subprocess.check_output(['git', '-C', str(target), 'rev-parse', 'HEAD'], text=True).strip()
        if actual != source['revision']:
            raise RuntimeError('Unexpected consumer revision: ' + name)
        print('Fetched ' + name, flush=True)


if __name__ == '__main__':
    fetch(Path(sys.argv[1]).resolve())
