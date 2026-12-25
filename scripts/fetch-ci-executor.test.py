#!/usr/bin/env python3
import gzip
import hashlib
import importlib.util
import json
import os
import pathlib
import subprocess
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
    def setUp(self):
        self.keys = tempfile.TemporaryDirectory()
        self.addCleanup(self.keys.cleanup)
        self.good = self.make_key('good')
        self.other = self.make_key('other')
        self.signers = pathlib.Path(self.keys.name) / 'good.signers'

    def make_key(self, name):
        key = pathlib.Path(self.keys.name) / name
        subprocess.run(['ssh-keygen', '-q', '-t', 'ed25519', '-N', '', '-C', name, '-f', str(key)], check=True)
        pub = ' '.join(key.with_name(name + '.pub').read_text().split()[:2])
        key.with_name(name + '.signers').write_text(f'# throwaway\nad4m-executor namespaces="ad4m-executor" {pub}\n')
        return key

    def sign(self, key, data, namespace='ad4m-executor'):
        file = pathlib.Path(self.keys.name) / 'to-sign'
        file.write_bytes(data)
        file.with_name('to-sign.sig').unlink(missing_ok=True)
        subprocess.run(['ssh-keygen', '-q', '-Y', 'sign', '-f', str(key), '-n', namespace, str(file)], check=True)
        return file.with_name('to-sign.sig').read_bytes()

    def run_fetch(self, change=None, archive=None, signature='good', signers=None):
        data = gzip.compress(BINARY)
        manifest = dict(commit=SHA, platform='linux-x64', file='ad4m-executor.gz', sha256=hashlib.sha256(data).hexdigest(), size=len(BINARY))
        signed = json.dumps(manifest).encode()
        manifest.update(change or {})
        body = json.dumps(manifest).encode()
        key = {'good': self.good, 'other': self.other, 'stale': self.good}.get(signature)
        sig = None if key is None else self.sign(key, signed if signature == 'stale' else body)
        def request(url, **kwargs):
            if url.endswith('manifest.json.sig'):
                if sig is None:
                    raise m.urllib.error.HTTPError(url, 404, 'not found', {}, None)
                return BytesIO(sig)
            return BytesIO(body if url.endswith('manifest.json') else (archive if archive is not None else data))
        with tempfile.TemporaryDirectory() as tmp, patch.object(m.urllib.request, 'urlopen', request):
            dest = pathlib.Path(tmp) / 'ad4m-executor'
            result = m.fetch(SHA, dest, timeout=0, signers=signers or self.signers)
            self.assertEqual(dest.read_bytes(), BINARY)
            return result

    def test_valid(self):
        self.assertEqual(self.run_fetch()['commit'], SHA)

    def test_missing_signature(self):
        with self.assertRaisesRegex(ValueError, 'no signature'):
            self.run_fetch(signature=None)

    def test_signature_by_another_key(self):
        with self.assertRaisesRegex(ValueError, 'signature does not verify'):
            self.run_fetch(signature='other')

    def test_manifest_changed_after_signing(self):
        with self.assertRaisesRegex(ValueError, 'signature does not verify'):
            self.run_fetch({'size': len(BINARY) + 1}, signature='stale')

    def test_no_pinned_key(self):
        empty = pathlib.Path(self.keys.name) / 'empty.signers'
        empty.write_text('# no key yet\n')
        with self.assertRaisesRegex(ValueError, 'no executor signing key is pinned'):
            self.run_fetch(signers=empty)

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
        body = json.dumps(manifest).encode()
        responses = [m.urllib.error.URLError('not published yet'), BytesIO(body), BytesIO(self.sign(self.good, body)), BytesIO(data)]
        with tempfile.TemporaryDirectory() as tmp, patch.object(m.urllib.request, 'urlopen', side_effect=responses), patch.object(m, 'time', Mock(monotonic=time.monotonic, sleep=Mock())) as clock:
            m.fetch(SHA, pathlib.Path(tmp) / 'executor', timeout=60, signers=self.signers)
            clock.sleep.assert_called_once()

    def test_bad_sha(self):
        with self.assertRaisesRegex(ValueError, 'full commit SHA'):
            m.fetch('../bad', '/unused')

    def test_cannot_start(self):
        real_run = subprocess.run

        def run(command, *args, **kwargs):
            # Only the unpacked executor fails to start; the signature check still runs.
            if str(command[0]).endswith('/executor'):
                raise RuntimeError('ABI mismatch')
            return real_run(command, *args, **kwargs)

        with patch.object(m.subprocess, 'run', run):
            with self.assertRaisesRegex(RuntimeError, 'ABI mismatch'):
                self.run_fetch()


if __name__ == '__main__':
    unittest.main()
