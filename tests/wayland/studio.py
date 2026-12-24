"""Exercise Readtable under LGE's private Wayland seat with an isolated init."""
from pathlib import Path
import os
import re
import runpy
from unittest.mock import patch
import statistics
import subprocess
import sys
import time

here = Path(__file__).resolve().parent
root = here.parent.parent
home = Path(os.environ["STUDIO_HOME"])
out = Path(os.environ["STUDIO_OUT"])
log = Path(os.environ["STUDIO_LOG"])


def seat():
    # Substitute the client only. Keep LGE's socket and seat isolation.
    script = Path(os.environ["STUDIO_ROOT"]) / "test/native-wayland.py"
    main = runpy.run_path(str(script))["main"]
    run = subprocess.run
    launched = False

    def run_client(command, **kwargs):
        nonlocal launched
        if command == ["sh", "native/lisp", "--script", "test/native-window.lisp"]:
            launched = True
            command = [sys.executable, "-B", str(Path(__file__).resolve()), "client"]
        return run(command, **kwargs)

    with patch.object(subprocess, "run", run_client):
        main()
    if not launched:
        raise RuntimeError("LGE did not launch the Symacs client")


def memory(pid):
    fields = Path(f"/proc/{pid}/status").read_text()
    return {key: int(n) for key, n in re.findall(r"(VmRSS|VmHWM):\s+(\d+)", fields)}


def exercise(app, start):
    def wait(offset=0):
        until = time.monotonic() + 25
        while time.monotonic() < until and app.poll() is None:
            with log.open("rb") as f:
                f.seek(offset)
                data = f.read().decode(errors="replace")
            if "FAIL " in data:
                raise AssertionError(data[-300:])
            frame = re.search(r"^FRAME (.+)\n", data, re.M)
            if frame:
                return frame.group(1).split()
            time.sleep(.002)
        raise RuntimeError(log.read_bytes()[-320:])

    def key(name):
        offset = log.stat().st_size
        sent = time.monotonic()
        subprocess.run([os.environ["LGE_WTYPE"], "-k", name], timeout=3, check=True)
        frame = wait(offset)
        delay = (time.monotonic() - sent) * 1000
        print(name, "%.1f" % delay, *frame, flush=True)
        return frame, delay

    def capture(frame):
        time.sleep(.45)
        path = out / (frame[4] + ".png")
        subprocess.run(["grim", str(path)], check=True, timeout=5)
        # Check the macro itself, not another token with a similar color.
        pixels = subprocess.check_output(["convert", str(path), "-crop", "164x20+16+67",
                                          "-depth", "8", "rgb:-"])
        for color in frame[5:7]:
            rgb = bytes.fromhex(color)
            assert any(pixels[i:i+3] == rgb for i in range(0, len(pixels), 3)), (path, color)

    first = wait()
    print("Ready", time.monotonic()-start, first, memory(app.pid), flush=True)
    data = log.read_text(errors="replace")
    scene = re.search(r"^SCENE (.+)$", data, re.M).group(1)
    (out/"scene.txt").write_text(scene+"\n")
    assert '"buffer"' in scene and '"echo"' in scene
    capture(first)
    seen = set()
    for _ in range(5):
        frame, _ = key("F6")
        seen.add(frame[4])
        capture(frame)
    assert len(seen) == 5 and frame[4] == first[4]
    assert key("F7")[0][4] == "readtable-princ"
    assert key("F7")[0][4] == first[4]
    delays = [key(k)[1] for k in ["j", "k"] * 10]
    edits = []
    for cycle in range(5):
        key("i")
        edits.extend(key(k)[1] for k in "abcdefghijklmnopqrst")
        subprocess.run([os.environ["LGE_WTYPE"], "-k", "Escape", "-s", "450"], check=True)
        last, _ = key("u")
        assert last[1] == "normal" and last[3:8] == first[3:8], last
        print("Edit/undo cycle", cycle + 1, memory(app.pid), flush=True)
    assert key("F8")[0][0] == "sxcl-eval-defun"
    print("Active", memory(app.pid), flush=True)
    time.sleep(3)
    print("Idle", memory(app.pid))
    for label, samples in [("movement", delays), ("typing", edits)]:
        print(label, "median/p95/max ms", statistics.median(samples), sorted(samples)[len(samples)*95//100-1], max(samples))
    guide, _ = key("F12")
    assert guide[0] == "readtable-guide" and int(guide[3]) > 500
    assert app.poll() is None
    print("PASS")


def client():
    if os.environ["XDG_RUNTIME_DIR"] != os.environ["LGE_TEST_DISPLAY"]:
        raise RuntimeError("Expected a private LGE display")
    env = dict(os.environ, HOME=str(home), XDG_CONFIG_HOME=str(home/"config"),
               XDG_CACHE_HOME=str(home/"cache"), XDG_STATE_HOME=str(home/"state"))
    cmd = [str(root/"symacs"), "-Q", "--wayland", "-f", "sxcl-scratch",
           "-l", env.get("STUDIO_INIT", str(home/"init.el")), "-L", env["READTABLE_ROOT"],
           "-L", str(Path(env["CL_TS_ROOT"])/"elisp"), "-l", str(here/"studio.el")]
    start = time.monotonic()
    with log.open("wb") as stream:
        app = subprocess.Popen(cmd, env=env, cwd=home, stdin=subprocess.DEVNULL,
                               stdout=stream, stderr=subprocess.STDOUT)
        try:
            exercise(app, start)
        finally:
            if app.poll() is None:
                app.terminate()
                app.wait(timeout=5)


if __name__ == "__main__":
    client() if sys.argv[1:] == ["client"] else seat()
