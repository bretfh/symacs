# SPDX-License-Identifier: GPL-3.0-or-later
"""A private pipe peer, independent of both editors' JSON codecs."""
import json
import sys
import time


def frame(**message):
    body = json.dumps(dict(jsonrpc="2.0", **message), ensure_ascii=False).encode("utf-8")
    return b"Content-Length: %d\r\n\r\n" % len(body) + body


source = sys.stdin.buffer
sink = sys.stdout.buffer
while header := source.readline():
    size = int(header.split(b":")[1])
    assert source.readline() == b"\r\n"
    request = json.loads(source.read(size))
    assert request["jsonrpc"] == "2.0"
    params = request["params"]
    method = request["method"]
    if method == "note":
        assert "id" not in request
        note = params
        continue
    if method == "failure":
        sink.write(frame(id=request["id"], error=dict(code=-32123, message="failed", data=note)))
        continue
    if method == "ignore":
        continue
    if method == "later":
        sink.write(frame(id=request["id"], result=params))
        continue
    assert method == "echo"
    packet = frame(method="progress", params=[1]) + frame(method="progress", params=[2])
    packet += frame(id=request["id"], result=params)
    # One partial header, two notifications and an incomplete UTF-8 character.
    split = packet.index("😀".encode()) + 1
    for chunk in (packet[:8], packet[8:split], packet[split:]):
        sink.write(chunk)
        sink.flush()
        time.sleep(0.02)
