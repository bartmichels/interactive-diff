#!/usr/bin/env python3
import pathlib
import shutil
import subprocess

repository_root = pathlib.Path(__file__).resolve().parent
page_target = 'src/compare-documents.html'
built_page = repository_root / '_build' / 'default' / page_target

subprocess.run(
    ['dune', 'build', '--profile', 'release', page_target],
    cwd=repository_root,
    check=True,
)

output_path = repository_root / 'compare-documents.html'
shutil.copyfile(built_page, output_path)
print('wrote', output_path.name, output_path.stat().st_size, 'bytes')
