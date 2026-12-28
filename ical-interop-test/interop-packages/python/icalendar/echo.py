# Implements the [ref:EchoProtocol].
import sys
import traceback

from icalendar import Calendar


def echo(stream):
    calendars = Calendar.from_ical(stream, multiple=True)
    # icalendar records the properties it cannot parse instead of raising.
    errors = [
        (component.name, component.errors)
        for calendar in calendars
        for component in calendar.walk()
        if component.errors
    ]
    if errors:
        raise ValueError(f"Errors while parsing: {errors}")
    return b"".join(calendar.to_ical() for calendar in calendars)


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
