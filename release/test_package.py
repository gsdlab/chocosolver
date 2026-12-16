"""Failures that must prevent an incomplete or altered release from being assembled."""
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

from package import assemble, dependency


class PackageFailures(unittest.TestCase):
    def test_corrupt_cached_dependency_is_rejected_without_redownload(self):
        with tempfile.TemporaryDirectory() as temporary:
            cache = Path(temporary)
            (cache / 'tool.jar').write_bytes(b'altered jar')
            with patch('urllib.request.urlopen') as download:
                with self.assertRaisesRegex(ValueError, 'Cached dependency checksum mismatch'):
                    dependency('tool.jar', {'url': 'https://example.invalid/tool.jar', 'sha256': '0' * 64}, cache)
                download.assert_not_called()

    def test_corrupt_download_is_not_cached(self):
        with tempfile.TemporaryDirectory() as temporary:
            cache = Path(temporary)
            with patch('urllib.request.urlopen') as download:
                download.return_value.__enter__.return_value.read.return_value = b'altered jar'
                with self.assertRaisesRegex(ValueError, 'Downloaded dependency checksum mismatch'):
                    dependency('tool.jar', {'url': 'https://example.invalid/tool.jar', 'sha256': '0' * 64}, cache)
            self.assertFalse((cache / 'tool.jar').exists())

    def test_missing_or_stale_packages_do_not_replace_an_existing_bundle(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            (root / 'pom.xml').write_text('<project xmlns="http://maven.apache.org/POM/4.0.0"><version>1.2.3</version></project>')
            (root / 'release').mkdir()
            (root / 'release/dependencies.json').write_text('{}')
            bundle = root / 'target/release/bundle'; bundle.mkdir(parents=True)
            sentinel = bundle / 'previous-release'; sentinel.write_text('keep')
            target = root / 'frontend/target'; target.mkdir(parents=True)
            for stale in (False, True):
                if stale:
                    (target / 'clafer-frontend-1.2.2-jar-with-dependencies.jar').write_bytes(b'stale')
                    (target / 'clafer-frontend-1.2.3-jar-with-dependencies.jar').write_bytes(b'current')
                with self.assertRaisesRegex(ValueError, 'Build exactly one current Maven package'):
                    assemble(root, root / 'cache')
                self.assertEqual('keep', sentinel.read_text())
                self.assertFalse((root / 'target/release/SHA256SUMS').exists())


if __name__ == '__main__':
    unittest.main()
