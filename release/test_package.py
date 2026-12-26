"""Failures that must prevent an incomplete or altered release from being assembled."""
from pathlib import Path
from email.utils import formatdate
import argparse
import hashlib
import io
import json
import sys
import tarfile
import tempfile
import unittest
from urllib.error import HTTPError
from unittest.mock import patch
import zipfile

from package import addition, assemble, dependency

# The release checks (ci/release.py) read the archives.
sys.path.insert(0, str(Path(__file__).resolve().parents[1] / 'ci'))


class DependencyDownloads(unittest.TestCase):
    def setUp(self):
        self.payload = b'verified dependency'
        self.pin = {'url': 'https://example.invalid/tool.jar',
                    'sha256': hashlib.sha256(self.payload).hexdigest()}

    def http_error(self, code=429, retry_after=None):
        headers = {} if retry_after is None else {'Retry-After': retry_after}
        return HTTPError(self.pin['url'], code, 'Download failed', headers, io.BytesIO())

    def test_transient_error_recovery_obeys_retry_after_and_caches_only_verified_bytes(self):
        now = 1609459200
        cases = [('7', 7), (formatdate(now + 12, usegmt=True), 12),
                 (None, 5), ('invalid', 5), ('-2', 5), ('0', 0),
                 (formatdate(now - 12, usegmt=True), 0), ('999999', 60)]
        for code, header, delay in [(code, header, delay)
                                    for code in (429, 502, 503, 504) for header, delay in cases]:
            with self.subTest(code=code, header=header), tempfile.TemporaryDirectory() as temporary:
                cache = Path(temporary)
                error = self.http_error(code, header)
                with patch('package.time.sleep') as sleep, patch('package.time.time', return_value=now), \
                        patch('urllib.request.urlopen', side_effect=[error, io.BytesIO(self.payload)]) as download:
                    result = dependency('tool.jar', self.pin, cache)
                sleep.assert_called_once_with(delay)
                self.assertEqual(2, download.call_count)
                self.assertTrue(error.fp.closed)
                self.assertEqual(cache / 'tool.jar', result)
                self.assertEqual(self.payload, result.read_bytes())

    def test_repeated_transient_errors_are_bounded_and_leave_no_cache(self):
        for codes in ([429] * 5, [502] * 5, [503] * 5, [504] * 5, [429, 502, 503, 504, 503]):
            with self.subTest(codes=codes), tempfile.TemporaryDirectory() as temporary:
                cache = Path(temporary)
                errors = [self.http_error(code) for code in codes]
                with patch('package.time.sleep') as sleep, \
                        patch('urllib.request.urlopen', side_effect=errors) as download:
                    with self.assertRaises(HTTPError) as raised:
                        dependency('tool.jar', self.pin, cache)
                self.assertIs(errors[-1], raised.exception)
                self.assertEqual(5, download.call_count)
                self.assertEqual([5, 10, 20, 40], [call.args[0] for call in sleep.call_args_list])
                self.assertTrue(all(error.fp.closed for error in errors))
                self.assertEqual([], list(cache.iterdir()))

    def test_last_attempt_can_recover_from_gateway_overload(self):
        with tempfile.TemporaryDirectory() as temporary:
            cache = Path(temporary)
            errors = [self.http_error(503) for _ in range(4)]
            with patch('package.time.sleep') as sleep, \
                    patch('urllib.request.urlopen', side_effect=[*errors, io.BytesIO(self.payload)]) as download:
                result = dependency('tool.jar', self.pin, cache)
            self.assertEqual(self.payload, result.read_bytes())
            self.assertEqual(5, download.call_count)
            self.assertEqual(4, sleep.call_count)
            self.assertTrue(all(error.fp.closed for error in errors))

    def test_permanent_error_after_gateway_error_stops_without_caching(self):
        with tempfile.TemporaryDirectory() as temporary:
            cache = Path(temporary)
            errors = [self.http_error(503), self.http_error(404)]
            with patch('package.time.sleep') as sleep, \
                    patch('urllib.request.urlopen', side_effect=errors) as download:
                with self.assertRaises(HTTPError) as raised:
                    dependency('tool.jar', self.pin, cache)
            self.assertIs(errors[-1], raised.exception)
            self.assertEqual(2, download.call_count)
            sleep.assert_called_once_with(5)
            self.assertTrue(all(error.fp.closed for error in errors))
            self.assertEqual([], list(cache.iterdir()))

    def test_other_http_errors_fail_without_retries_or_cache(self):
        for code in (400, 401, 403, 404, 500, 501, 505):
            with self.subTest(code=code), tempfile.TemporaryDirectory() as temporary:
                cache = Path(temporary)
                error = HTTPError(self.pin['url'], code, 'Failure', {}, io.BytesIO())
                with patch('package.time.sleep') as sleep, \
                        patch('urllib.request.urlopen', side_effect=error) as download:
                    with self.assertRaises(HTTPError) as raised:
                        dependency('tool.jar', self.pin, cache)
                self.assertIs(error, raised.exception)
                download.assert_called_once()
                sleep.assert_not_called()
                self.assertEqual([], list(cache.iterdir()))

    def test_checksum_failure_after_retry_is_not_retried_or_cached(self):
        for code in (429, 502, 503, 504):
            with self.subTest(code=code), tempfile.TemporaryDirectory() as temporary:
                cache = Path(temporary)
                with patch('package.time.sleep') as sleep, \
                        patch('urllib.request.urlopen', side_effect=[self.http_error(code, '0'), io.BytesIO(b'corrupt')]) as download:
                    with self.assertRaisesRegex(ValueError, 'Downloaded dependency checksum mismatch'):
                        dependency('tool.jar', self.pin, cache)
                self.assertEqual(2, download.call_count)
                sleep.assert_called_once_with(0)
                self.assertEqual([], list(cache.iterdir()))

    def test_verified_cache_does_not_download_or_wait(self):
        with tempfile.TemporaryDirectory() as temporary:
            cache = Path(temporary)
            (cache / 'tool.jar').write_bytes(self.payload)
            with patch('urllib.request.urlopen') as download, patch('package.time.sleep') as sleep:
                result = dependency('tool.jar', self.pin, cache)
            self.assertEqual(self.payload, result.read_bytes())
            download.assert_not_called()
            sleep.assert_not_called()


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
                self.assertEqual([], list((root / 'target/release').glob('*.sha256')))

    @staticmethod
    def project(root):
        (root / 'pom.xml').write_text('<project xmlns="http://maven.apache.org/POM/4.0.0"><version>1.2.3</version></project>')
        (root / 'release').mkdir()
        (root / 'release/dependencies.json').write_text('{}')
        for doc in ('LICENSE', 'CHANGES.md', 'README.md', 'release/README.md', 'release/THIRD_PARTY.md',
                    'release/ECORE-LICENSE', 'lsp/README.md', 'docs/cli.md', 'docs/language-and-backends.md'):
            path = root / doc
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text('doc\n')
        for tool, (module, artifact) in (('claferc', ('frontend', 'clafer-frontend')),
                                         ('clafersg', ('solver', 'clafersg')),
                                         ('clafer-ls', ('lsp', 'clafer-language-server'))):
            target = root / module / 'target'; target.mkdir(parents=True)
            (target / f'{artifact}-1.2.3-jar-with-dependencies.jar').write_bytes(b'jar')
            (root / module / tool).write_bytes(b'#!/bin/sh\r\nexec java "$@"\r\n')
            (root / 'release' / (tool + '.cmd')).write_bytes(b'@echo off\njava %*\n')

    def test_launchers_and_checksums_have_platform_line_endings(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            self.project(root)
            assemble(root, root / 'cache')
            bundle = root / 'target/release/bundle'
            for tool in ('claferc', 'clafersg', 'clafer-ls'):
                self.assertNotIn(b'\r', (bundle / tool).read_bytes())
                self.assertIn(b'\r\n', (bundle / (tool + '.cmd')).read_bytes())
            for archive in ('clafer-tools-java-1.2.3.tar.gz', 'clafer-tools-java-1.2.3.zip'):
                self.assertNotIn(b'\r', (root / 'target/release' / (archive + '.sha256')).read_bytes())

    def test_archives_unpack_into_one_folder_with_added_files(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            self.project(root)
            libraries = root / 'libraries'
            (libraries / 'linux-x86_64').mkdir(parents=True)
            (libraries / 'linux-x86_64/libminisatprover.so').write_bytes(b'so')
            (libraries / 'windows-x86_64').mkdir()
            (libraries / 'windows-x86_64/minisatprover.dll').write_bytes(b'dll')
            (root / 'notes.txt').write_text('notes\n')
            output = root / 'target/release'; output.mkdir(parents=True)
            (output / 'SHA256SUMS').write_text('old\n')
            (output / 'clafer-java-1.2.2.tar.gz').write_bytes(b'old')
            assemble(root, root / 'cache', [addition('lib=' + str(libraries)), addition('doc/notes.txt=' + str(root / 'notes.txt'))])
            self.assertEqual(['clafer-tools-java-1.2.3.tar.gz', 'clafer-tools-java-1.2.3.tar.gz.sha256',
                              'clafer-tools-java-1.2.3.zip', 'clafer-tools-java-1.2.3.zip.sha256'],
                             sorted(p.name for p in output.iterdir() if p.is_file()))
            added = {'lib/linux-x86_64/libminisatprover.so', 'lib/windows-x86_64/minisatprover.dll', 'doc/notes.txt'}
            bundled_docs = {'clafersg-README.md', 'docs/cli.md', 'docs/language-and-backends.md', 'lsp/README.md'}
            manifest = json.loads((output / 'bundle/manifest.json').read_text())
            self.assertLessEqual(added | bundled_docs, set(manifest['files']))
            with tarfile.open(output / 'clafer-tools-java-1.2.3.tar.gz') as archive:
                names = archive.getnames()
                self.assertEqual(0o644, archive.getmember('clafer-tools-1.2.3/lib/linux-x86_64/libminisatprover.so').mode)
                self.assertEqual(0o644, archive.getmember('clafer-tools-1.2.3/docs/cli.md').mode)
                self.assertEqual(0o644, archive.getmember('clafer-tools-1.2.3/lsp/README.md').mode)
                self.assertEqual(0o755, archive.getmember('clafer-tools-1.2.3/clafersg').mode)
            with zipfile.ZipFile(output / 'clafer-tools-java-1.2.3.zip') as archive:
                self.assertEqual(names, archive.namelist())
            self.assertTrue(all(name.startswith('clafer-tools-1.2.3/') for name in names))
            self.assertLessEqual({'clafer-tools-1.2.3/' + name for name in added}, set(names))
            # The release checks read the nested files and the per-archive checksums.
            from release import digest, extract
            for archive in ('clafer-tools-java-1.2.3.tar.gz', 'clafer-tools-java-1.2.3.zip'):
                line = (output / (archive + '.sha256')).read_text()
                self.assertEqual(digest(output / archive) + '  ' + archive + '\n', line)
                bundle, extracted = extract(output / archive, root / 'extracted' / archive)
                self.assertEqual(manifest, extracted)
                self.assertEqual(b'dll', (bundle / 'lib/windows-x86_64/minisatprover.dll').read_bytes())

    def test_added_files_cannot_replace_bundled_files(self):
        for destination in ('clafersg.jar', 'manifest.json', 'clafersg/extra', 'docs/cli.md', 'lsp/README.md'):
            with self.subTest(destination=destination), tempfile.TemporaryDirectory() as temporary:
                root = Path(temporary)
                self.project(root)
                (root / 'extra').write_bytes(b'extra')
                with self.assertRaisesRegex(ValueError, 'would replace a bundled file'):
                    assemble(root, root / 'cache', [addition(destination + '=' + str(root / 'extra'))])
                self.assertFalse((root / 'target/release/bundle').exists())

    def test_added_destinations_stay_in_the_bundle(self):
        with tempfile.TemporaryDirectory() as temporary:
            for value in ('lib', '=' + temporary, '../lib=' + temporary, '/lib=' + temporary, 'c:/lib=' + temporary,
                          'lib=' + temporary + '/missing'):
                with self.subTest(value=value), self.assertRaises(argparse.ArgumentTypeError):
                    addition(value)


if __name__ == '__main__':
    unittest.main()
