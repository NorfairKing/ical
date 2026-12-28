// Implements the [ref:EchoProtocol].
import biweekly.Biweekly;
import biweekly.ICalendar;
import java.io.ByteArrayOutputStream;
import java.io.InputStream;
import java.io.OutputStream;
import java.io.PrintWriter;
import java.io.StringWriter;
import java.nio.charset.StandardCharsets;
import java.util.List;

public class Echo {
  static byte[] echo(String request) {
    try {
      List<ICalendar> calendars = Biweekly.parse(request).all();
      if (calendars.size() != 1) {
        return ("Eexpected one calendar, got " + calendars.size()).getBytes(StandardCharsets.UTF_8);
      }
      return ("O" + Biweekly.write(calendars.get(0)).go()).getBytes(StandardCharsets.UTF_8);
    } catch (Exception e) {
      StringWriter trace = new StringWriter();
      e.printStackTrace(new PrintWriter(trace));
      return ("E" + trace).getBytes(StandardCharsets.UTF_8);
    }
  }

  public static void main(String[] args) throws Exception {
    InputStream in = System.in;
    OutputStream out = System.out;
    ByteArrayOutputStream request = new ByteArrayOutputStream();
    int b;
    while ((b = in.read()) != -1) {
      if (b == 0) {
        out.write(echo(request.toString(StandardCharsets.UTF_8)));
        out.write(0);
        out.flush();
        request.reset();
      } else {
        request.write(b);
      }
    }
  }
}
