// Implements the [ref:EchoProtocol].
import ICAL from "ical.js";

function echo(request) {
  try {
    const parsed = ICAL.parse(request);
    // ICAL.parse returns one component, or a list when there are several.
    if (Array.isArray(parsed[0])) {
      return Buffer.from(`Eexpected one calendar, got ${parsed.length}`, "utf8");
    }
    const rendered = new ICAL.Component(parsed).toString();
    return Buffer.concat([Buffer.from("O"), Buffer.from(rendered, "utf8")]);
  } catch (e) {
    return Buffer.from("E" + (e.stack || String(e)), "utf8");
  }
}

let pending = Buffer.alloc(0);
process.stdin.on("data", (chunk) => {
  pending = Buffer.concat([pending, chunk]);
  let end;
  while ((end = pending.indexOf(0)) !== -1) {
    const request = pending.subarray(0, end).toString("utf8");
    pending = pending.subarray(end + 1);
    process.stdout.write(Buffer.concat([echo(request), Buffer.from([0])]));
  }
});
