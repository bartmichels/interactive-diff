#!/usr/bin/env python3
import pathlib

repository_root = pathlib.Path(__file__).resolve().parent
source_directory = repository_root / 'src'


def read_source(name):
    return (source_directory / name).read_text()


page = ''.join([
    read_source('head.html'),
    '\n',
    read_source('body.html'),
    '\n<script>\n',
    read_source('wikeddiff.js'),
    '\n</script>\n<script>\n',
    read_source('app.js'),
    '\n</script>\n',
])

output_path = repository_root / 'compare-documents.html'
output_path.write_text(page)
print('wrote', output_path.name, len(page), 'bytes')
