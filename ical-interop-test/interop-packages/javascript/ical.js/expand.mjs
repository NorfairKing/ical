// Implements the [ref:ExpansionProtocol].
import ICAL from "ical.js";

function expand(request) {
  const separator = request.indexOf("\r\n");
  const limit = ICAL.Time.fromDateString(
    request.slice(0, separator).replace(/(....)(..)(..)/, "$1-$2-$3"),
  );
  const calendar = new ICAL.Component(ICAL.parse(request.slice(separator + 2)));
  for (const timezone of calendar.getAllSubcomponents("vtimezone")) {
    ICAL.TimezoneService.register(new ICAL.Timezone(timezone));
  }
  const event = calendar.getFirstSubcomponent("vevent");
  const start = event.getFirstPropertyValue("dtstart");
  const rule = event.getFirstPropertyValue("rrule");
  // ical.js looks for the next instance until the end of the rule, however late
  // that is.
  // The margin is for the difference between local time and UTC.
  const end = limit.clone();
  end.adjust(2, 0, 0, 0);
  if (!rule.until || end.compare(rule.until) < 0) {
    rule.until = end;
  }
  const iterator = rule.iterator(start);
  // ical.js leaves out a DTSTART that does not match the rule, but it is always
  // the first instance.
  const starts = [render(start)];
  let next;
  while ((next = iterator.next()) && next.compareDateOnlyTz(limit, limit.zone) <= 0) {
    starts.push(render(next));
  }
  return starts.join("\n");
}

function render(start) {
  const isLocal = start.isDate || start.zone === ICAL.Timezone.localTimezone;
  return (isLocal ? start : start.convertToZone(ICAL.Timezone.utcTimezone)).toICALString();
}

let pending = Buffer.alloc(0);
process.stdin.on("data", (chunk) => {
  pending = Buffer.concat([pending, chunk]);
  let end;
  while ((end = pending.indexOf(0)) !== -1) {
    const request = pending.subarray(0, end).toString("utf8");
    pending = pending.subarray(end + 1);
    let response;
    try {
      response = "O" + expand(request);
    } catch (e) {
      response = "E" + (e.stack || String(e));
    }
    process.stdout.write(response + "\0");
  }
});
