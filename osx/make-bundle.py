#!/usr/bin/env python3
"""Build a self-contained XMI-MSIM.app (and optionally a dmg) from a Meson
installation configured with -Dmac-integration=true and Homebrew.

    osx/make-bundle.py --prefix <install prefix> --deps <deps prefix> \
        --data <xmimsimdata.h5> --version <version> --output <dir> [--dmg]

Layout (what src/xmi_resources_mac.m and bin/xmimsim-gui-osx.m expect):

    Contents/MacOS/xmimsim-gui            the GUI
    Contents/Resources/xmimsim, ...       command line tools
    Contents/Resources/xmimsimdata.h5     data file
    Contents/Resources/xmimsim-1.0.dtd    for the XML catalog
    Contents/Resources/xmimsim-cl.so      OpenCL/Metal plug-ins
    Contents/Resources/sources            X-ray source plug-ins
    Contents/Resources/lib                every non-system dylib, GTK modules
    Contents/Resources/share, etc         GTK, GLib, PLplot runtime data

Every non-system library reference becomes @rpath/<name>, and every Mach-O
file gets a single LC_RPATH pointing from its own location to
Contents/Resources/lib.
"""

import argparse
import glob
import os
import re
import shutil
import subprocess
import sys

SRCDIR = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))


def run(*cmd, **kw):
    return subprocess.run(cmd, check=True, text=True, capture_output=True, **kw).stdout


def is_macho(path):
    if os.path.islink(path) or not os.path.isfile(path):
        return False
    with open(path, 'rb') as f:
        magic = f.read(4)
    return magic in (b'\xcf\xfa\xed\xfe', b'\xca\xfe\xba\xbe', b'\xce\xfa\xed\xfe')


def load_commands(path):
    """(install id, dependencies, rpaths, minos) of a Mach-O file."""
    out = run('otool', '-l', path)
    ident, deps, rpaths, minos = None, [], [], None
    cmd = None
    for line in out.splitlines():
        line = line.strip()
        if line.startswith('cmd '):
            cmd = line.split()[1]
        elif line.startswith('name ') and cmd in ('LC_LOAD_DYLIB', 'LC_LOAD_WEAK_DYLIB',
                                                  'LC_REEXPORT_DYLIB', 'LC_ID_DYLIB'):
            name = line.split()[1]
            if cmd == 'LC_ID_DYLIB':
                ident = name
            else:
                deps.append(name)
        elif line.startswith('path ') and cmd == 'LC_RPATH':
            rpaths.append(line.split()[1])
        elif line.startswith('minos ') and cmd == 'LC_BUILD_VERSION':
            minos = line.split()[1]
    return ident, deps, rpaths, minos


def is_system(dep):
    return dep.startswith('/usr/lib/') or dep.startswith('/System/')


class Bundler:
    def __init__(self, args):
        self.args = args
        self.brew = run('brew', '--prefix').strip()
        self.app = os.path.join(args.output, 'XMI-MSIM.app')
        self.contents = os.path.join(self.app, 'Contents')
        self.res = os.path.join(self.contents, 'Resources')
        self.lib = os.path.join(self.res, 'lib')
        # bundled file -> the file it was copied from
        self.origin = {}
        self.search = [os.path.join(args.prefix, 'lib'), os.path.join(args.deps, 'lib'),
                       os.path.join(self.brew, 'lib'),
                       os.path.join(self.brew, 'opt', 'gcc', 'lib', 'gcc', 'current')]

    # -- copying ---------------------------------------------------------
    def copy(self, src, dst):
        os.makedirs(os.path.dirname(dst), exist_ok=True)
        shutil.copy2(os.path.realpath(src), dst)
        os.chmod(dst, 0o755 if is_macho(dst) else 0o644)
        if is_macho(dst):
            self.origin[dst] = os.path.realpath(src)
        return dst

    def copytree(self, src, dst):
        if not os.path.isdir(src):
            print(f'  (not found: {src})')
            return
        shutil.copytree(src, dst, symlinks=False, dirs_exist_ok=True)
        for root, _, files in os.walk(dst):
            for f in files:
                p = os.path.join(root, f)
                if is_macho(p):
                    self.origin[p] = os.path.join(src, os.path.relpath(p, dst))

    # -- dependency resolution -------------------------------------------
    def resolve(self, dep, origin, rpaths):
        odir = os.path.dirname(origin)
        def subst(p):
            return p.replace('@loader_path', odir).replace('@executable_path', odir)
        if dep.startswith('@rpath/'):
            name = dep[len('@rpath/'):]
            for r in [subst(r) for r in rpaths] + self.search:
                cand = os.path.join(r, name)
                if os.path.exists(cand):
                    return os.path.realpath(cand)
            return None
        if dep.startswith('@'):
            cand = subst(dep)
            return os.path.realpath(cand) if os.path.exists(cand) else None
        return os.path.realpath(dep) if os.path.exists(dep) else None

    def collect_dylibs(self):
        done = set()
        while True:
            todo = [f for f in self.origin if f not in done]
            if not todo:
                break
            for f in todo:
                done.add(f)
                _, deps, rpaths, _ = load_commands(self.origin[f])
                for dep in deps:
                    if is_system(dep):
                        continue
                    real = self.resolve(dep, self.origin[f], rpaths)
                    if real is None:
                        sys.exit(f'cannot resolve {dep} needed by {self.origin[f]}')
                    dst = os.path.join(self.lib, os.path.basename(dep))
                    if dst not in self.origin:
                        self.copy(real, dst)

    def relink(self):
        minos = []
        for f in sorted(self.origin):
            ident, deps, rpaths, m = load_commands(f)
            if m:
                minos.append(tuple(int(x) for x in m.split('.')))
            cmd = ['install_name_tool']
            rel = os.path.relpath(self.lib, os.path.dirname(f))
            rpath = '@loader_path' if rel == '.' else f'@loader_path/{rel}'
            for r in dict.fromkeys(rpaths):
                if r != rpath:
                    cmd += ['-delete_rpath', r]
            if rpath not in rpaths:
                cmd += ['-add_rpath', rpath]
            if ident is not None:
                cmd += ['-id', '@rpath/' + os.path.basename(f)]
            for dep in deps:
                if not is_system(dep):
                    cmd += ['-change', dep, '@rpath/' + os.path.basename(dep)]
            run(*cmd, f)
        return max(minos) if minos else None

    def check(self):
        bad = []
        for f in sorted(self.origin):
            _, deps, rpaths, _ = load_commands(f)
            for dep in deps:
                if is_system(dep):
                    continue
                if not dep.startswith('@rpath/') or \
                        not os.path.exists(os.path.join(self.lib, dep[len('@rpath/'):])):
                    bad.append(f'{f}: {dep}')
        if bad:
            sys.exit('unbundled references:\n  ' + '\n  '.join(bad))

    def sign(self):
        for f in sorted(self.origin):
            run('codesign', '--force', '--sign', '-', f)
        run('codesign', '--force', '--sign', '-', self.app)

    # -- the bundle ------------------------------------------------------
    def build(self):
        a = self.args
        prefix, brew, res = a.prefix, self.brew, self.res
        if os.path.exists(self.app):
            shutil.rmtree(self.app)
        print('* binaries')
        self.copy(os.path.join(prefix, 'bin', 'xmimsim-gui'),
                  os.path.join(self.contents, 'MacOS', 'xmimsim-gui'))
        for exe in sorted(glob.glob(os.path.join(prefix, 'bin', '*'))):
            if os.path.basename(exe) != 'xmimsim-gui' and is_macho(exe):
                self.copy(exe, os.path.join(res, os.path.basename(exe)))
        for mod in glob.glob(os.path.join(prefix, 'lib', 'xmimsim', '*.so')):
            self.copy(mod, os.path.join(res, os.path.basename(mod)))
        self.copytree(os.path.join(prefix, 'lib', 'xmimsim-gui', 'sources'),
                      os.path.join(res, 'sources'))

        print('* XMI-MSIM data')
        shutil.copy(a.data, os.path.join(res, 'xmimsimdata.h5'))
        for f in glob.glob(os.path.join(prefix, 'share', 'xmimsim', '*')):
            if os.path.isfile(f):
                shutil.copy(f, res)
        for f in ['License.rtf', 'icons/Logo_xmi_msim.png'] + \
                glob.glob(os.path.join(SRCDIR, 'icons', '*.icns')):
            shutil.copy(os.path.join(SRCDIR, f), res)
        self.copytree(os.path.join(prefix, 'lib', 'girepository-1.0'),
                      os.path.join(self.lib, 'girepository-1.0'))

        print('* GTK runtime')
        share = os.path.join(res, 'share')
        schemas = os.path.join(share, 'glib-2.0', 'schemas')
        os.makedirs(schemas)
        for x in glob.glob(os.path.join(brew, 'share', 'glib-2.0', 'schemas', 'org.gtk.Settings.*.xml')) + \
                glob.glob(os.path.join(prefix, 'share', 'glib-2.0', 'schemas', '*.xml')):
            shutil.copy(x, schemas)
        run('glib-compile-schemas', schemas)
        self.copytree(os.path.join(brew, 'share', 'icons', 'Adwaita'),
                      os.path.join(share, 'icons', 'Adwaita'))
        hicolor = os.path.join(share, 'icons', 'hicolor')
        self.copytree(os.path.join(prefix, 'share', 'icons', 'hicolor'), hicolor)
        os.makedirs(hicolor, exist_ok=True)
        shutil.copy(os.path.join(brew, 'share', 'icons', 'hicolor', 'index.theme'), hicolor)
        icon_cache = shutil.which('gtk3-update-icon-cache') or shutil.which('gtk-update-icon-cache')
        run(icon_cache, '-q', '-f', '-t', hicolor)

        pixbuf = os.path.join(self.lib, 'gdk-pixbuf-2.0', '2.10.0')
        self.copytree(os.path.join(brew, 'lib', 'gdk-pixbuf-2.0', '2.10.0', 'loaders'),
                      os.path.join(pixbuf, 'loaders'))
        loaders = sorted(glob.glob(os.path.join(pixbuf, 'loaders', '*.so')))
        cache = run('gdk-pixbuf-query-loaders', *loaders) if loaders else ''
        # bin/xmimsim-gui-osx.m puts the bundle location back at run time
        with open(os.path.join(pixbuf, 'loaders.cache'), 'w') as f:
            f.write(cache.replace(os.path.realpath(res), '@RESOURCES@').replace(res, '@RESOURCES@'))

        self.copytree(os.path.join(brew, 'lib', 'gio', 'modules'),
                      os.path.join(self.lib, 'gio', 'modules'))
        cert = os.path.join(res, 'etc', 'openssl', 'cert.pem')
        os.makedirs(os.path.dirname(cert))
        shutil.copy(os.path.join(brew, 'etc', 'ca-certificates', 'cert.pem'), cert)

        print('* PLplot')
        plplot = sorted(glob.glob(os.path.join(brew, 'share', 'plplot*')))
        if plplot:
            self.copytree(plplot[-1], os.path.join(share, 'plplot'))
        drivers = sorted(glob.glob(os.path.join(brew, 'lib', 'plplot*', 'drivers')))
        if drivers:
            self.copytree(drivers[-1], os.path.join(self.lib, 'plplot', 'drivers'))

        print('* libraries')
        self.collect_dylibs()
        minos = self.relink()
        self.check()

        print('* Info.plist')
        with open(os.path.join(SRCDIR, 'osx', 'Info.plist.in')) as f:
            plist = f.read()
        plist = plist.replace('@VERSION@', a.version)
        plist = plist.replace('@MINIMUM_SYSTEM_VERSION@',
                              '.'.join(map(str, minos[:2])) if minos else '11.0')
        with open(os.path.join(self.contents, 'Info.plist'), 'w') as f:
            f.write(plist)

        print('* signing (ad hoc)')
        self.sign()
        print(f'{self.app}: {len(self.origin)} Mach-O files, minimum macOS '
              f'{".".join(map(str, minos[:2])) if minos else "?"}')

    def dmg(self):
        stage = os.path.join(self.args.output, 'dmg')
        shutil.rmtree(stage, ignore_errors=True)
        os.makedirs(stage)
        run('ditto', self.app, os.path.join(stage, 'XMI-MSIM.app'))
        os.symlink('/Applications', os.path.join(stage, 'Applications'))
        arch = os.uname().machine
        out = os.path.join(self.args.output, f'XMI-MSIM-{self.args.version}-{arch}.dmg')
        run('hdiutil', 'create', '-volname', 'XMI-MSIM', '-srcfolder', stage,
            '-ov', '-format', 'UDZO', out)
        shutil.rmtree(stage)
        print(out)


def main():
    p = argparse.ArgumentParser(description=__doc__.split('\n')[0])
    p.add_argument('--prefix', required=True)
    p.add_argument('--deps', required=True)
    p.add_argument('--data', required=True)
    p.add_argument('--version', required=True)
    p.add_argument('--output', required=True)
    p.add_argument('--dmg', action='store_true')
    args = p.parse_args()
    for k in ('prefix', 'deps', 'data', 'output'):
        setattr(args, k, os.path.abspath(getattr(args, k)))
    b = Bundler(args)
    b.build()
    if args.dmg:
        b.dmg()


if __name__ == '__main__':
    main()
