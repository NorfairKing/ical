# Implements the [ref:EchoProtocol].
require "icalendar"

$stdin.binmode
$stdout.binmode

def echo(request)
  calendars = Icalendar::Calendar.parse(request.force_encoding(Encoding::UTF_8))
  return "Eexpected one calendar, got #{calendars.length}" unless calendars.length == 1

  "O#{calendars.first.to_ical}"
rescue StandardError => e
  "E#{e.class}: #{e.message}"
end

$stdin.each_line("\0") do |request|
  $stdout.write(echo(request.chomp("\0")).b, "\0")
  $stdout.flush
end
