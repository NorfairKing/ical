# Implements the [ref:EchoProtocol].
import sys
import traceback

import vobject


def echo(request):
    calendar = vobject.readOne(request.decode("utf-8"))
    return calendar.serialize().encode("utf-8")


def requests():
    buffer = b""
    while chunk := sys.stdin.buffer.read1(65536):
        *complete, buffer = (buffer + chunk).split(b"\0")
        yield from complete


for request in requests():
    try:
        response = b"O" + echo(request)
    except Exception:
        response = b"E" + traceback.format_exc().encode()
    sys.stdout.buffer.write(response + b"\0")
    sys.stdout.buffer.flush()
