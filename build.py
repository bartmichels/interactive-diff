#!/usr/bin/env python3
import pathlib
import subprocess
import sys

repository_root = pathlib.Path(__file__).resolve().parent
source_directory = repository_root / 'src'
bundle_target = 'src/main/compare_documents.bc.js'
bundle_path = repository_root / '_build' / 'default' / bundle_target


def read_source(name):
    return (source_directory / name).read_text()


def build_bundle():
    subprocess.run(
        ['dune', 'build', '--profile', 'release', bundle_target],
        cwd=repository_root,
        check=True,
    )
    if not bundle_path.exists():
        print('dune reported success but', bundle_path, 'is missing', file=sys.stderr)
        raise SystemExit(1)
    return bundle_path.read_text()


page = ''.join([
    read_source('head.html'),
    '\n',
    read_source('body.html'),
    '\n<script>\n',
    build_bundle(),
    '\n</script>\n',
])

output_path = repository_root / 'compare-documents.html'
output_path.write_text(page)
print('wrote', output_path.name, len(page), 'bytes')
