"""Obtain and authenticate the 2022 H2 archive used by the upstream cleaner."""
import hashlib
import os
from pathlib import Path
import shutil
from urllib.request import Request, urlopen

URL = 'https://historicaldata.net/file/options_sample_2022H2.zip'
ARCHIVE_SHA256 = '8517b069f4d41e44f950dc79a3cdab694359b0fae91664190011e39dd8e48b76'


def verified_archive(requested_path, temp_dir):
    local = requested_path or os.environ.get('SPXW_RAW_ZIP')
    if local:
        source = Path(local).expanduser().resolve(strict=True)
    else:
        source = temp_dir/'options_sample_2022H2.zip'
        print(f'Downloading {URL}', flush=True)
        req = Request(URL, headers={'User-Agent': 'academic-barrier-pricing-research'})
        with urlopen(req, timeout=90) as response, source.open('wb') as target:
            shutil.copyfileobj(response, target)
    with source.open('rb') as stream:
        checksum = hashlib.file_digest(stream, 'sha256').hexdigest()
    if checksum != ARCHIVE_SHA256:
        raise ValueError(f'Unexpected source ZIP SHA-256: {checksum}')
    return source
