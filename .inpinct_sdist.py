import tarfile, glob, os
for p in sorted(glob.glob('dist-sdist/*.tar.gz')):
    t = tarfile.open(p)
    names = t.getnames()
    print('sdist:', os.path.basename(p), 'total', len(names))
    hits = [n for n in names if 'fixtures' in n or 'tools' in n or n.endswith('.ply') or 'scan3d' in n]
    print('  ', sorted(hits))
