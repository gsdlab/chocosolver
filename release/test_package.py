"""Failures that must prevent an incomplete or altered release from being assembled."""
from pathlib import Path
from email.utils import formatdate
import hashlib
import io
import tempfile
import unittest
from urllib.error import HTTPError
from unittest.mock import patch

from package import assemble, dependency


class DependencyDownloads(unittest.TestCase):
    def setUp(self):
        self.payload = b'verified dependency'
        self.pin = {'url': 'https://example.invalid/tool.jar',
                    'sha256': hashlib.sha256(self.payload).hexdigest()}

    def rate_limit(self, retry_after=None):
        headers = {} if retry_after is None else {'Retry-After': retry_after}
        return HTTPError(self.pin['url'], 429, 'Too Many Requests', headers, io.BytesIO())

    def test_rate_limit_recovery_obeys_retry_after_and_caches_only_verified_bytes(self):
        now = 1609459200
        cases = [('7', 7), (formatdate(now + 12, usegmt=True), 12),
                 (None, 5), ('invalid', 5), ('-2', 5), ('0', 0),
                 (formatdate(now - 12, usegmt=True), 0), ('999999', 60)]
        for header, delay in cases:
            with self.subTest(header=header), tempfile.TemporaryDirectory() as temporary:
                cache = Path(temporary)
                error = self.rate_limit(header)
                with patch('package.time.sleep') as sleep, patch('package.time.time', return_value=now), \
                        patch('urllib.request.urlopen', side_effect=[error, io.BytesIO(self.payload)]) as download:
                    result = dependency('tool.jar', self.pin, cache)
                sleep.assert_called_once_with(delay)
                self.assertEqual(2, download.call_count)
                self.assertTrue(error.fp.closed)
                self.assertEqual(cache / 'tool.jar', result)
                self.assertEqual(self.payload, result.read_bytes())

    def test_repeated_rate_limits_are_bounded_and_leave_no_cache(self):
        with tempfile.TemporaryDirectory() as temporary:
            cache = Path(temporary)
            errors = [self.rate_limit() for _ in range(5)]
            with patch('package.time.sleep') as sleep, \
                    patch('urllib.request.urlopen', side_effect=errors) as download:
                with self.assertRaises(HTTPError) as raised:
                    dependency('tool.jar', self.pin, cache)
            self.assertIs(errors[-1], raised.exception)
            self.assertEqual(5, download.call_count)
            self.assertEqual([5, 10, 20, 40], [call.args[0] for call in sleep.call_args_list])
            self.assertTrue(all(error.fp.closed for error in errors))
            self.assertEqual([], list(cache.iterdir()))

    def test_other_http_errors_fail_without_retries_or_cache(self):
        for code in (403, 404, 503):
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
        with tempfile.TemporaryDirectory() as temporary:
            cache = Path(temporary)
            with patch('package.time.sleep') as sleep, \
                    patch('urllib.request.urlopen', side_effect=[self.rate_limit('0'), io.BytesIO(b'corrupt')]) as download:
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
                self.assertFalse((root / 'target/release/SHA256SUMS').exists())

    def test_launchers_and_checksums_have_platform_line_endings(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            (root / 'pom.xml').write_text('<project xmlns="http://maven.apache.org/POM/4.0.0"><version>1.2.3</version></project>')
            (root / 'release').mkdir()
            (root / 'release/dependencies.json').write_text('{}')
            for doc in ('LICENSE', 'CHANGES.md', 'README.md', 'release/README.md', 'release/THIRD_PARTY.md', 'release/ECORE-LICENSE'):
                (root / doc).write_text('doc\n')
            for tool, (module, artifact) in (('claferc', ('frontend', 'clafer-frontend')),
                                             ('clafersg', ('solver', 'clafersg')),
                                             ('clafer-ls', ('lsp', 'clafer-language-server'))):
                target = root / module / 'target'; target.mkdir(parents=True)
                (target / f'{artifact}-1.2.3-jar-with-dependencies.jar').write_bytes(b'jar')
                (root / module / tool).write_bytes(b'#!/bin/sh\r\nexec java "$@"\r\n')
                (root / 'release' / (tool + '.cmd')).write_bytes(b'@echo off\njava %*\n')
            assemble(root, root / 'cache')
            bundle = root / 'target/release/bundle'
            for tool in ('claferc', 'clafersg', 'clafer-ls'):
                self.assertNotIn(b'\r', (bundle / tool).read_bytes())
                self.assertIn(b'\r\n', (bundle / (tool + '.cmd')).read_bytes())
            self.assertNotIn(b'\r', (root / 'target/release/SHA256SUMS').read_bytes())


if __name__ == '__main__':
    unittest.main()
