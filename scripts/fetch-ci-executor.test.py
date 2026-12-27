#!/usr/bin/env python3
import gzip
import hashlib
import importlib.util
import json
import pathlib
import tempfile
import time
import unittest
from unittest.mock import Mock, patch
from io import BytesIO

spec = importlib.util.spec_from_file_location('fetcher', pathlib.Path(__file__).with_name('fetch-ci-executor.py'))
m = importlib.util.module_from_spec(spec)
spec.loader.exec_module(m)
SHA = 'a' * 40
BINARY = b'#!/bin/sh\necho ad4m-executor-test\n'


class FetchTests(unittest.TestCase):
    def run_fetch(self, change=None, archive=None):
        data = gzip.compress(BINARY)
        manifest = dict(commit=SHA, platform='linux-x64', file='ad4m-executor.gz', sha256=hashlib.sha256(data).hexdigest(), size=len(BINARY))
        manifest.update(change or {})
        def request(url, **kwargs):
            return BytesIO(json.dumps(manifest).encode() if url.endswith('manifest.json') else (archive if archive is not None else data))
        with tempfile.TemporaryDirectory() as tmp, patch.object(m.urllib.request, 'urlopen', request):
            dest = pathlib.Path(tmp) / 'ad4m-executor'
            result = m.fetch(SHA, dest, timeout=0)
            self.assertEqual(dest.read_bytes(), BINARY)
            return result

    def test_valid(self):
        self.assertEqual(self.run_fetch()['commit'], SHA)

    def test_wrong_commit(self):
        with self.assertRaisesRegex(ValueError, 'commit/platform'):
            self.run_fetch({'commit': 'b' * 40})

    def test_wrong_platform(self):
        with self.assertRaisesRegex(ValueError, 'commit/platform'):
            self.run_fetch({'platform': 'macos-arm64'})

    def test_path_escape(self):
        with self.assertRaisesRegex(ValueError, 'filename'):
            self.run_fetch({'file': '../executor.gz'})

    def test_corrupt(self):
        with self.assertRaisesRegex(ValueError, 'checksum mismatch'):
            self.run_fetch(archive=b'corrupt')

    def test_wrong_size(self):
        with self.assertRaisesRegex(ValueError, 'size mismatch'):
            self.run_fetch({'size': len(BINARY) + 1})

    def test_timeout(self):
        with patch.object(m.urllib.request, 'urlopen', side_effect=m.urllib.error.URLError('missing')):
            with self.assertRaisesRegex(ValueError, 'deadline'):
                m.fetch(SHA, '/unused', timeout=0)

    def test_retry_then_published(self):
        data = gzip.compress(BINARY)
        manifest = dict(commit=SHA, platform='linux-x64', file='ad4m-executor.gz', sha256=hashlib.sha256(data).hexdigest(), size=len(BINARY))
        responses = [m.urllib.error.URLError('not published yet'), BytesIO(json.dumps(manifest).encode()), BytesIO(data)]
        with tempfile.TemporaryDirectory() as tmp, patch.object(m.urllib.request, 'urlopen', side_effect=responses), patch.object(m, 'time', Mock(monotonic=time.monotonic, sleep=Mock())) as clock:
            m.fetch(SHA, pathlib.Path(tmp) / 'executor', timeout=60)
            clock.sleep.assert_called_once()

    def test_bad_sha(self):
        with self.assertRaisesRegex(ValueError, 'full commit SHA'):
            m.fetch('../bad', '/unused')

    def test_cannot_start(self):
        with patch.object(m.subprocess, 'run', side_effect=RuntimeError('ABI mismatch')):
            with self.assertRaisesRegex(RuntimeError, 'ABI mismatch'):
                self.run_fetch()


if __name__ == '__main__':
    unittest.main()
