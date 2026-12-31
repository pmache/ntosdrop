#!/bin/bash
# Builds the x86 NTOSDrop kernel under Wine with the compiler from tools/x86.
# Works on a copy, because the build writes into the source tree.
#
# Usage: hiroshima/build-kernel.sh output-directory
set -euo pipefail

root=$(cd "$(dirname "$0")/.." && pwd)
out=$(mkdir -p "$1" && cd "$1" && pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

git -C "$root" archive HEAD base public tools/x86 | tar x -C "$work"

# The tag ends up in the file version and in the BuildLab registry value. The
# build number stays 3790, the one Windows Server 2003 expects.
tag=3790.ntosdrop.$(date +%y%m%d-%H%M)
sed -i "s/3790\.svr03_sp1_rtm\.[0-9-]*/$tag/" "$work/public/sdk/inc/ntverkp.h"
grep -q "HIROSHIMA_TAG \"$tag\"" "$work/public/sdk/inc/ntverkp.h"

export WINEPATH="Z:${work//\//\\}\\tools\\x86" WINEDEBUG=-all
ntos=$work/base/ntos

cd "$ntos/init"
wine rc /r /i ../../../public/sdk/inc /fo ../BUILD/PREBUILT/i386/NTOSKRNL.res ntoskrnl.rc

cd "$ntos"
modules="rtl config ex ob se mm ke ps io\\iomgr io cache lpc dbgk raw fstub fsrtl wmi perf init"
printf '%s\n' $modules | sed 's/\\/\\\\/' |
    xargs -P "$(nproc)" -I{} sh -c 'wine nmake -nologo x86= "$1.build" > "$2/$(echo "$1" | tr "\\\\" _).log" 2>&1 ||
        { echo "$1 failed"; cat "$2/$(echo "$1" | tr "\\\\" _).log"; exit 1; }' _ {} "$work"
wine nmake -nologo x86= kernel > "$work/link.log" 2>&1 || { cat "$work/link.log"; exit 1; }

cp BUILD/EXE/ntkrnlmp.exe "$out/ntosdrop.exe"
cp BUILD/EXE/ntkrnlmp.pdb "$out/ntkrnlmp.pdb"
echo "Built $out/ntosdrop.exe, version 5.2.$tag"
