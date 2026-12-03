# Fork-only: compares two renderings of a talk.
#   compare-pdf.py <own.pdf> <api.pdf> <family> <scratch-dir>
import glob, os, re, shutil, subprocess, sys

own, api, family, scratch = sys.argv[1:5]
ok = True

def info(path):
    if not os.path.exists(path) or os.path.getsize(path) == 0:
        return None
    data = open(path, 'rb').read()
    pages = None
    if shutil.which('pdfinfo'):
        out = subprocess.run(['pdfinfo', path], capture_output=True, text=True).stdout
        m = re.search(r'Pages:\s+(\d+)', out)
        pages = int(m.group(1)) if m else None
    fonts = sorted(set(m.decode().split('+')[-1]
                       for m in re.findall(rb'/FontName\s*/([A-Za-z0-9+-]+)', data)))
    return pages, fonts

for name, path in (('own loader', own), ('add-font-file!', api)):
    i = info(path)
    if i is None:
        print(f'{name}: NO PDF')
        if path == api:
            ok = False
        continue
    print(f'{name}: {i[0]} pages; fonts: {", ".join(i[1])}')

a, b = info(own), info(api)
key = family.replace(' ', '')
if b is not None:
    uses = any(key in f for f in b[1])
    print(f'add-font-file! PDF embeds {family}: {uses}')
    ok = ok and uses
if a is not None and b is not None:
    if a[0] is not None:
        same = a[0] == b[0]
        print(f'same page count: {same}')
        ok = ok and same
    print(f'same set of embedded fonts: {a[1] == b[1]}')

def rasterize(path, out):
    os.makedirs(out, exist_ok=True)
    subprocess.run(['pdftoppm', '-r', '24', '-gray', path, os.path.join(out, 'p')], check=True)
    return sorted(glob.glob(os.path.join(out, 'p*.pgm')))

def pixels(path):
    data = open(path, 'rb').read()
    # binary PGM: "P5 <w> <h> <max>\n" then the bytes
    m = re.match(rb'P5\s+(\d+)\s+(\d+)\s+(\d+)\s', data)
    return int(m.group(1)), int(m.group(2)), data[m.end():]

if a is not None and b is not None and shutil.which('pdftoppm'):
    pa = rasterize(own, os.path.join(scratch, 'own'))
    pb = rasterize(api, os.path.join(scratch, 'api'))
    identical = 0
    worst = (0.0, None)
    differing = 0
    for i, (fa, fb) in enumerate(zip(pa, pb), 1):
        wa, ha, da = pixels(fa)
        wb, hb, db = pixels(fb)
        if (wa, ha) != (wb, hb):
            print(f'page {i}: different size')
            ok = False
            continue
        if da == db:
            identical += 1
            continue
        differing += 1
        mean = sum(abs(x - y) for x, y in zip(da, db)) / len(da)
        if mean > worst[0]:
            worst = (mean, i)
    print(f'rendered pages at 24 dpi: {identical} identical, {differing} differ; '
          f'largest mean difference {worst[0]:.3f} of 255 (page {worst[1]})')
else:
    print('page images not compared (need both PDFs and pdftoppm)')

sys.exit(0 if ok else 1)
