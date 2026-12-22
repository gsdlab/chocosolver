import contextlib
import io
import json
from pathlib import Path
import shutil
import tempfile
import unittest
from verify import verify


class ReferenceIntegrityTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name) / 'reference'
        source = Path(__file__).resolve().parents[2] / 'reference/clafer'
        shutil.copytree(source, self.root)

    def test_original_capture_is_complete(self):
        with contextlib.redirect_stdout(io.StringIO()):
            verify(self.root)

    def test_changed_expected_output_fails(self):
        path = next((self.root / 'test/cli/rich').glob('*.properties'))
        path.write_text(path.read_text() + 'unexpected=value\n')
        with self.assertRaisesRegex(RuntimeError, 'reference changed'):
            verify(self.root)

    def test_removed_case_fails_even_if_manifest_is_edited(self):
        path = next((self.root / 'test/cli/rich').glob('*.properties'))
        manifest_path = self.root / 'manifest.json'
        manifest = json.loads(manifest_path.read_text())
        del manifest['files'][path.relative_to(self.root).as_posix()]
        path.unlink()
        manifest_path.write_text(json.dumps(manifest))
        with self.assertRaisesRegex(RuntimeError, 'Incomplete CLI reference'):
            verify(self.root)

    def test_missing_experimental_layout_mode_fails_even_if_manifest_is_edited(self):
        manifest_path = self.root / 'manifest.json'
        manifest = json.loads(manifest_path.read_text())
        del manifest['runs']['nl']
        for path in (self.root / 'test/cli/nl').iterdir():
            del manifest['files'][path.relative_to(self.root).as_posix()]
        shutil.rmtree(self.root / 'test/cli/nl')
        manifest_path.write_text(json.dumps(manifest))
        with self.assertRaisesRegex(RuntimeError, 'Incomplete CLI capture modes'):
            verify(self.root)

    def test_missing_experimental_layout_case_fails_even_if_manifest_is_edited(self):
        path = next((self.root / 'test/cli/nl').glob('*.properties'))
        manifest_path = self.root / 'manifest.json'
        manifest = json.loads(manifest_path.read_text())
        del manifest['files'][path.relative_to(self.root).as_posix()]
        path.unlink()
        manifest_path.write_text(json.dumps(manifest))
        with self.assertRaisesRegex(RuntimeError, 'Incomplete CLI reference: nl'):
            verify(self.root)

    def test_changed_experimental_layout_flags_fails_even_if_manifest_is_edited(self):
        manifest_path = self.root / 'manifest.json'
        manifest = json.loads(manifest_path.read_text())
        manifest['runs']['nl'] = ['-m', 'clafer', '-so']
        manifest_path.write_text(json.dumps(manifest))
        with self.assertRaisesRegex(RuntimeError, 'Unexpected CLI capture flags'):
            verify(self.root)

    def test_unrecorded_file_fails(self):
        (self.root / 'unexpected').write_text('unexpected')
        with self.assertRaisesRegex(RuntimeError, 'inventory changed'):
            verify(self.root)

    def test_broken_symlink_fails(self):
        try:
            (self.root / 'dangling').symlink_to('does-not-exist')
        except OSError:
            self.skipTest('symlinks are not permitted in this environment')
        with self.assertRaisesRegex(RuntimeError, 'inventory changed'):
            verify(self.root)

    def test_missing_license_fails_even_if_manifest_is_edited(self):
        manifest_path = self.root / 'manifest.json'
        manifest = json.loads(manifest_path.read_text())
        del manifest['files']['LICENSE']
        (self.root / 'LICENSE').unlink()
        manifest_path.write_text(json.dumps(manifest))
        with self.assertRaisesRegex(RuntimeError, 'Missing reference license'):
            verify(self.root)


if __name__ == '__main__':
    unittest.main()
