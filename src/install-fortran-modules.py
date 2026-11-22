#!/usr/bin/env python3
"""Install the Fortran module files of libxmimsim.

Usage: install-fortran-modules.py <library path> <include subdir> <module>...

Meson writes the .mod files of a target next to the target or in its private
directory, depending on the version; look in both. Compilers differ in the
case of the file name, so match case-insensitively.
"""
import os
import shutil
import sys

lib, subdir, modules = sys.argv[1], sys.argv[2], sys.argv[3:]
builddir = os.path.dirname(lib)
candidates = [builddir]
candidates += [os.path.join(builddir, d) for d in os.listdir(builddir) if d.endswith('.p')]

found = {}
for d in candidates:
    for f in os.listdir(d):
        stem, ext = os.path.splitext(f)
        if ext.lower() == '.mod' and stem.lower() in modules:
            found.setdefault(stem.lower(), os.path.join(d, f))

missing = sorted(set(modules) - set(found))
if missing:
    sys.exit('Fortran modules not found in {}: {}'.format(builddir, ', '.join(missing)))

prefix = os.environ.get('MESON_INSTALL_DESTDIR_PREFIX', os.environ.get('MESON_INSTALL_PREFIX', ''))
dest = os.path.join(prefix, subdir)
os.makedirs(dest, exist_ok=True)
for path in found.values():
    target = os.path.join(dest, os.path.basename(path))
    if not os.environ.get('MESON_INSTALL_QUIET'):
        print('Installing {} to {}'.format(path, dest))
    shutil.copy2(path, target)
