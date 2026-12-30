// Implements the [ref:ExpansionProtocol].
import java.io.ByteArrayOutputStream;
import java.io.InputStream;
import java.io.OutputStream;
import java.io.PrintWriter;
import java.io.StringReader;
import java.io.StringWriter;
import java.nio.charset.StandardCharsets;
import java.time.Instant;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.time.OffsetDateTime;
import java.time.ZoneOffset;
import java.time.ZonedDateTime;
import java.time.format.DateTimeFormatter;
import java.time.temporal.Temporal;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import net.fortuna.ical4j.data.CalendarBuilder;
import net.fortuna.ical4j.model.Calendar;
import net.fortuna.ical4j.model.Component;
import net.fortuna.ical4j.model.Property;
import net.fortuna.ical4j.model.property.DtStart;
import net.fortuna.ical4j.model.property.RRule;

public class Expand {
  static final DateTimeFormatter LOCAL = DateTimeFormatter.ofPattern("uuuuMMdd'T'HHmmss");
  static final DateTimeFormatter UTC = DateTimeFormatter.ofPattern("uuuuMMdd'T'HHmmss'Z'").withZone(ZoneOffset.UTC);

  static String expand(String request) throws Exception {
    int separator = request.indexOf("\r\n");
    LocalDate limit = LocalDate.parse(request.substring(0, separator), DateTimeFormatter.BASIC_ISO_DATE);
    Calendar calendar = new CalendarBuilder().build(new StringReader(request.substring(separator + 2)));
    Component event = calendar.getComponents(Component.VEVENT).get(0);
    DtStart<Temporal> start = event.getRequiredProperty(Property.DTSTART);
    RRule<Temporal> rule = event.getRequiredProperty(Property.RRULE);
    Temporal seed = start.getDate();
    // ical4j leaves out a DTSTART that does not match the rule, but it is always
    // the first instance.
    return Stream.concat(Stream.of(seed), rule.getRecur().getDates(seed, seed, endOf(limit, seed)).stream())
        .map(Expand::render)
        .collect(Collectors.joining("\n"));
  }

  static Temporal endOf(LocalDate limit, Temporal like) {
    if (like instanceof LocalDate) {
      return limit;
    }
    LocalDateTime end = limit.atTime(LocalTime.of(23, 59, 59));
    if (like instanceof LocalDateTime) {
      return end;
    }
    if (like instanceof ZonedDateTime) {
      return end.atZone(((ZonedDateTime) like).getZone());
    }
    if (like instanceof OffsetDateTime) {
      return end.atOffset(((OffsetDateTime) like).getOffset());
    }
    return end.toInstant(ZoneOffset.UTC);
  }

  static String render(Temporal start) {
    if (start instanceof LocalDate) {
      return DateTimeFormatter.BASIC_ISO_DATE.format(start);
    }
    if (start instanceof LocalDateTime) {
      return LOCAL.format(start);
    }
    return UTC.format(Instant.from(start));
  }

  static String respond(String request) {
    try {
      return "O" + expand(request);
    } catch (Exception e) {
      StringWriter trace = new StringWriter();
      e.printStackTrace(new PrintWriter(trace));
      return "E" + trace;
    }
  }

  public static void main(String[] args) throws Exception {
    // Without this, ical4j gives up on a rule after a thousand intervals without
    // an instance.
    System.setProperty("net.fortuna.ical4j.recur.maxincrementcount", "0");
    InputStream in = System.in;
    OutputStream out = System.out;
    ByteArrayOutputStream request = new ByteArrayOutputStream();
    int b;
    while ((b = in.read()) != -1) {
      if (b == 0) {
        out.write(respond(request.toString(StandardCharsets.UTF_8)).getBytes(StandardCharsets.UTF_8));
        out.write(0);
        out.flush();
        request.reset();
      } else {
        request.write(b);
      }
    }
  }
}
