"""Run the loader on good and damaged .xbe files. Uses Wine outside Windows."""
import os
import struct
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor

from pe2xbe import convert

build = os.path.abspath(sys.argv[1])
command = [os.path.join(build, "xbeload.exe")]
if os.name != "nt":
    command.insert(0, "wine")


def load(name):
    with open(os.path.join(build, name), "rb") as f:
        return f.read()


def patched(data, offset, value):
    return data[:offset] + struct.pack("<I", value) + data[offset + 4:]


hello = load("hello.xbe")
GREETING = "Hello from an Xbox program"
GOOD = [GREETING, "Kernel version 1.0.", "Data: 1234 0", "Pool: ok",
        "String: 9 Hiroshima", "Delay: ok", "returned to firmware (1)"]
SECTION = 0x178

# name, file contents, exit code, expected text, forbidden text
CASES = [
    ("retail", hello, 0, ["retail program"] + GOOD, "not reached"),
    ("debug", convert(load("hello.pe"), "debug"), 0, ["debug program"] + GOOD, "not reached"),
    ("missing export", load("missing.xbe"), 3,
     ["before", "AvSetDisplayMode (kernel export 3) is not implemented, called from 000110"], "not reached"),
    ("privileged instruction", load("privileged.xbe"), 4,
     ["before", "c0000096 (privileged instruction)"], None),
    ("empty", b"", 2, ["too short"], None),
    ("not an xbe", b"MZ" + hello[2:], 2, ["not an .xbe"], GREETING),
    ("truncated", hello[:0x1100], 2, ["damaged section"], GREETING),
    ("other base", patched(hello, 0x104, 0x20000), 3, ["base address"], GREETING),
    ("huge image", patched(hello, 0x10C, 0xFFFFFFFF), 2, ["image size"], GREETING),
    ("section count", patched(hello, 0x11C, 0x10000001), 2, ["section table"], GREETING),
    ("section outside", patched(hello, SECTION + 4, 0x7FFE0000), 2, ["damaged section 0"], GREETING),
    ("section wraps", patched(hello, SECTION + 8, 0xFFFFFFFF), 2, ["damaged section 0"], GREETING),
    ("wrong keys", patched(hello, 0x128, 0), 2, ["neither"], GREETING),
    ("tls", patched(hello, 0x12C, 0x11000), 3, ["thread-local"], GREETING),
]



def run(case):
    name, data, code, wanted, forbidden = case
    path = os.path.join(folder, name + " ż.xbe")
    with open(path, "wb") as f:
        f.write(data)
    result = subprocess.run(command + [path], capture_output=True, timeout=60,
                            env={**os.environ, "WINEDEBUG": "-all", "LC_ALL": "C.UTF-8"})
    text = (result.stdout + result.stderr).decode("utf-8", "replace")
    if (result.returncode == code and all(w in text for w in wanted)
            and not (forbidden and forbidden in text)):
        return "ok   " + name, True
    return "FAIL %s\n  exit code %d, expected %d\n%s" % (name, result.returncode, code, text), False


with tempfile.TemporaryDirectory() as folder, ThreadPoolExecutor(4) as pool:
    results = list(pool.map(run, CASES))
for line, _ in results:
    print(line)
sys.exit(not all(ok for _, ok in results))
