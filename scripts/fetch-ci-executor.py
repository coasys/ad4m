#!/usr/bin/env python3
"""Fetch CircleCI's public, commit-addressed Linux executor; failure means source fallback."""
import argparse
import hashlib
import json
import os
import pathlib
import re
import subprocess
import tempfile
import time
import urllib.error
import urllib.request

BASE = 'https://executor.ad4m.dev'
VERIFY = pathlib.Path(__file__).with_name('executor-verify.sh')
SIGNERS = pathlib.Path(__file__).with_name('executor-signers')


def verify_manifest(manifest_bytes, signature, signers):
    """Raises ValueError unless `signature` is a pinned key's signature of the manifest bytes."""
    with tempfile.TemporaryDirectory() as tmp:
        (pathlib.Path(tmp) / 'manifest.json').write_bytes(manifest_bytes)
        if signature is not None:
            (pathlib.Path(tmp) / 'manifest.json.sig').write_bytes(signature)
        result = subprocess.run(['bash', str(VERIFY), '--signature-only', tmp, 'manifest.json', str(signers)],
                                capture_output=True, text=True, timeout=60)
    if result.returncode != 0:
        raise ValueError(result.stderr.strip().replace('executor-verify: ', '') or 'manifest signature check failed')


def fetch(sha, dest, timeout=2700, interval=30, base=BASE, signers=SIGNERS):
    if not re.fullmatch(r'[0-9a-f]{40}', sha):
        raise ValueError('expected a full commit SHA')
    deadline = time.monotonic() + timeout
    while True:
        try:
            with urllib.request.urlopen(f'{base}/{sha}/manifest.json', timeout=30) as response:
                manifest_bytes = response.read()
            break
        except (urllib.error.URLError, TimeoutError):
            if time.monotonic() >= deadline:
                raise ValueError('publication unavailable before deadline')
            time.sleep(min(interval, max(0, deadline - time.monotonic())))
    # The manifest is signed. Nothing in it is read, and no binary is fetched, before the pinned key has verified it.
    try:
        with urllib.request.urlopen(f'{base}/{sha}/manifest.json.sig', timeout=30) as response:
            signature = response.read()
    except (urllib.error.URLError, TimeoutError):
        signature = None
    verify_manifest(manifest_bytes, signature, signers)
    manifest = json.loads(manifest_bytes)
    if manifest.get('commit') != sha or manifest.get('platform') != 'linux-x64':
        raise ValueError('manifest commit/platform mismatch')
    file = manifest.get('file')
    if file not in ('ad4m-executor.zst', 'ad4m-executor.gz'):
        raise ValueError('unexpected artifact filename')
    digest = manifest.get('sha256', '')
    size = manifest.get('size', 0)
    if not re.fullmatch(r'[0-9a-f]{64}', digest) or not isinstance(size, int) or not 0 < size < 2_000_000_000:
        raise ValueError('invalid checksum/size')
    dest = pathlib.Path(dest)
    dest.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=dest.parent) as tmp:
        archive = pathlib.Path(tmp) / file
        hasher = hashlib.sha256()
        with urllib.request.urlopen(f'{base}/{sha}/{file}', timeout=120) as response, archive.open('wb') as out:
            total = 0
            while chunk := response.read(1024 * 1024):
                total += len(chunk)
                if total > 1_000_000_000:
                    raise ValueError('compressed artifact too large')
                hasher.update(chunk)
                out.write(chunk)
        if hasher.hexdigest() != digest:
            raise ValueError('artifact checksum mismatch')
        binary = pathlib.Path(tmp) / 'executor'
        with binary.open('wb') as out:
            subprocess.run(['zstd' if file.endswith('.zst') else 'gzip', '-dc', str(archive)], stdout=out, check=True, timeout=120)
        if binary.stat().st_size != size:
            raise ValueError('uncompressed size mismatch')
        binary.chmod(0o755)
        # --version is a startup/ABI check, not SHA evidence. The signed manifest binds the SHA to
        # the compressed checksum; the CLI does not print its commit.
        subprocess.run([str(binary.resolve()), '--version'], check=True, timeout=30)
        os.replace(binary, dest)
    return manifest


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('sha')
    parser.add_argument('destination')
    parser.add_argument('--timeout', type=int, default=2700)
    args = parser.parse_args()
    try:
        fetch(args.sha, args.destination, timeout=args.timeout)
        print(f'Reusing CircleCI executor for {args.sha}')
        return 0
    except Exception as error:
        print(f'CircleCI executor unavailable: {error}; falling back to source build', flush=True)
        return 1


if __name__ == '__main__':
    raise SystemExit(main())
