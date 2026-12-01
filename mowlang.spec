# -*- mode: python ; coding: utf-8 -*-
"""PyInstaller configuration for the standalone MowLang interpreter."""

from pathlib import Path
from PyInstaller.utils.hooks import collect_data_files

project_root = Path(SPECPATH)
source_root = project_root / "src"

# tzdata contains zoneinfo files required by TIME.LTZ/UTZ in a frozen build.
tzdata_files = collect_data_files("tzdata")

a = Analysis(
    [str(source_root / "mowlang.py")],
    pathex=[str(source_root)],
    binaries=[],
    datas=tzdata_files + [(str(source_root / "VERSION.txt"), ".")],
    hiddenimports=[
        "MowImports", "MowTime", "MowDebug", "MowErrors",
        "MowMethods", "MowTypes", "MowUtils",
    ],
    hookspath=[],
    hooksconfig={},
    runtime_hooks=[],
    excludes=["tkinter"],
    noarchive=False,
    optimize=0,
)
pyz = PYZ(a.pure)

exe = EXE(
    pyz,
    a.scripts,
    a.binaries,
    a.datas,
    [],
    name='MowLang',
    debug=False,
    bootloader_ignore_signals=False,
    strip=False,
    upx=True,
    upx_exclude=[],
    runtime_tmpdir=None,
    console=True,
    disable_windowed_traceback=False,
    argv_emulation=False,
    target_arch=None,
    codesign_identity=None,
    entitlements_file=None,
)
