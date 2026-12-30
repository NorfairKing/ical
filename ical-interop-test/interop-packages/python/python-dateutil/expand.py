# Implements the [ref:ExpansionProtocol].
import datetime
import io
import re
import sys
import traceback

from dateutil import rrule, tz


def expand(request):
    limit, calendar = request.decode().split("\r\n", 1)
    limit = datetime.datetime.strptime(limit, "%Y%m%d").date()
    # Without this, dateutil looks for instances until the year 9999.
    datetime.MAXYEAR = limit.year
    lines = calendar.replace("\r\n ", "").split("\r\n")
    event = lines[lines.index("BEGIN:VEVENT"):lines.index("END:VEVENT")]
    [start] = [line for line in event if line.startswith("DTSTART")]
    [rule] = [line for line in event if line.startswith("RRULE")]
    tzids = {}
    if "BEGIN:VTIMEZONE" in lines:
        zones = tz.tzical(io.StringIO("\n".join(lines)))
        tzids = {name: zones.get(name) for name in zones.keys()}
    starts = rrule.rrulestr(f"{start}\n{rule}", tzids=tzids)
    # dateutil leaves out a DTSTART that does not match the rule, but it is
    # always the first instance.
    found = {starts._dtstart}
    for instance in starts:
        if instance.date() > limit:
            break
        found.add(instance)
    is_date = re.match("DTSTART.*;VALUE=DATE:", start) is not None
    return "\n".join(render(instance, is_date) for instance in found).encode()


def render(instance, is_date):
    if is_date:
        return instance.strftime("%Y%m%d")
    if instance.tzinfo is None:
        return instance.strftime("%Y%m%dT%H%M%S")
    in_utc = instance.astimezone(datetime.timezone.utc)
    return in_utc.strftime("%Y%m%dT%H%M%SZ")


def requests():
    buffer = b""
    while chunk := sys.stdin.buffer.read1(65536):
        *complete, buffer = (buffer + chunk).split(b"\0")
        yield from complete


for request in requests():
    try:
        response = b"O" + expand(request)
    except Exception:
        response = b"E" + traceback.format_exc().encode()
    sys.stdout.buffer.write(response + b"\0")
    sys.stdout.buffer.flush()
