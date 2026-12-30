"""Failure controls for the checks of extracted release archives."""
import json
from pathlib import Path
import sys
import tempfile
import unittest
import zipfile

sys.path.insert(0, str(Path(__file__).resolve().parent))
import release


class ReleaseTest(unittest.TestCase):
    def setUp(self):
        self.work = tempfile.TemporaryDirectory(); self.addCleanup(self.work.cleanup)
        self.directory = Path(self.work.name)

    def bundle(self):
        bundle = self.directory / 'bundle'; bundle.mkdir()
        (bundle / 'claferc.jar').write_bytes(b'jar')
        manifest = {'version': '0.6.1', 'files': {'claferc.jar': release.digest(bundle / 'claferc.jar')}}
        (bundle / 'manifest.json').write_text(json.dumps(manifest), encoding='utf-8')
        return bundle, manifest

    def test_bundle_integrity_rejects_extra_or_modified_files(self):
        bundle, manifest = self.bundle()
        release.verify_bundle_unchanged(bundle, manifest)
        (bundle / 'injected.jar').write_bytes(b'extra')
        with self.assertRaisesRegex(RuntimeError, 'altered'):
            release.verify_bundle_unchanged(bundle, manifest)
        (bundle / 'injected.jar').unlink()
        (bundle / 'claferc.jar').write_bytes(b'modified')
        with self.assertRaisesRegex(RuntimeError, 'modified'):
            release.verify_bundle_unchanged(bundle, manifest)

    def test_suite_does_not_modify_installed_bundle(self):
        bundle, manifest = self.bundle()
        checks = self.directory / 'checks'; checks.mkdir()
        suite = release.Suite(release.ROOT, checks, installed=bundle)
        self.assertNotEqual(suite.trap.parent, bundle)
        suite.detector_control()
        release.verify_bundle_unchanged(bundle, manifest)

    def test_archive_rejects_haskell_tool_even_with_valid_checksum(self):
        tools = ('clafer', 'claferIG', 'claferig', 'CLAFERIG.EXE', 'claferIG.exe', 'claferIG.cmd', 'claferIG.bat')
        for index, tool in enumerate(tools):
            with self.subTest(tool=tool):
                # One folder per case: macOS and Windows ignore case, so claferIG and claferig would collide.
                case = self.directory / ('case' + str(index)); case.mkdir()
                bundle = case / 'bundle'; bundle.mkdir()
                names = [name + suffix for name in ('claferc', 'clafersg', 'clafer-ls')
                         for suffix in ('', '.cmd', '.jar')] + [tool]
                for name in names: (bundle / name).write_bytes(b'fixture')
                manifest = {'files': {name: release.digest(bundle / name) for name in names}}
                (bundle / 'manifest.json').write_text(json.dumps(manifest))
                archive = case / 'archive.zip'
                with zipfile.ZipFile(archive, 'w') as package:
                    for entry in bundle.iterdir():
                        info = zipfile.ZipInfo('bundle/' + entry.name)
                        info.external_attr = 0o100755 << 16
                        package.writestr(info, entry.read_bytes())
                with self.assertRaisesRegex(RuntimeError, 'must not appear in the Java archive'):
                    release.extract(archive, case / 'extracted')

    def test_archive_rejects_broken_doc_links_even_with_valid_checksum(self):
        cases = (
            ('missing-file', '[missing](docs/nope.md)\n', 'unresolved relative link'),
            ('broken-anchor', '[bad](docs/cli.md#does-not-exist)\n', 'broken anchor'),
        )
        for index, (label, readme, expected_error) in enumerate(cases):
            with self.subTest(label=label):
                case = self.directory / ('doc-case-' + str(index)); case.mkdir()
                bundle = case / 'bundle'; bundle.mkdir()
                names = [name + suffix for name in ('claferc', 'clafersg', 'clafer-ls')
                         for suffix in ('', '.cmd', '.jar')]
                for name in names:
                    (bundle / name).write_bytes(b'fixture')
                (bundle / 'docs').mkdir()
                (bundle / 'docs/cli.md').write_text('# CLI\n', encoding='utf-8')
                (bundle / 'README.md').write_text(readme, encoding='utf-8')
                all_files = names + ['docs/cli.md', 'README.md']
                manifest = {'version': '0.6.2', 'files': {name: release.digest(bundle / name) for name in all_files}}
                (bundle / 'manifest.json').write_text(json.dumps(manifest), encoding='utf-8')
                archive = case / 'archive.zip'
                with zipfile.ZipFile(archive, 'w') as package:
                    for rel in all_files + ['manifest.json']:
                        info = zipfile.ZipInfo('bundle/' + rel)
                        info.external_attr = (0o100755 if rel in ('claferc', 'clafersg', 'clafer-ls') else 0o100644) << 16
                        package.writestr(info, (bundle / rel).read_bytes())
                with self.assertRaisesRegex(RuntimeError, expected_error):
                    release.extract(archive, case / 'extracted')


if __name__ == '__main__': unittest.main()
