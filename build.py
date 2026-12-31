#!/usr/bin/env python3
import pathlib

repository_root = pathlib.Path(__file__).resolve().parent
source_directory = repository_root / 'src'

def read(name):
    return (source_directory / name).read_text()

page = (
    read('head.html') + "\n"
    + read('body.html') + "\n"
    + "<script>\n" + read('wikeddiff.js') + "\n</script>\n"
    + "<script>\n" + read('app.js') + "\n</script>\n"
)

output_path = repository_root / 'compare-documents.html'
output_path.write_text(page)
print('wrote', output_path, len(page), 'bytes')
