// Implements the [ref:EchoProtocol].
import java.io.ByteArrayOutputStream;
import java.io.InputStream;
import java.io.OutputStream;
import java.io.PrintWriter;
import java.io.StringReader;
import java.io.StringWriter;
import java.nio.charset.StandardCharsets;
import net.fortuna.ical4j.data.CalendarBuilder;
import net.fortuna.ical4j.model.Calendar;

public class Echo {
  static byte[] echo(String request) {
    try {
      Calendar calendar = new CalendarBuilder().build(new StringReader(request));
      return ("O" + calendar.toString()).getBytes(StandardCharsets.UTF_8);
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
