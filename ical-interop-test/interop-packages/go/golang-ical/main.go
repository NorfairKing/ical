// Implements the [ref:EchoProtocol].
package main

import (
	"bufio"
	"fmt"
	"os"
	"strings"

	ics "github.com/arran4/golang-ical"
)

func echo(request string) (response string) {
	defer func() {
		if r := recover(); r != nil {
			response = fmt.Sprintf("Epanic: %v", r)
		}
	}()
	// The library follows these only when asked to.
	//
	// RFC 5545 section 3.1:
	//
	//	Content lines are delimited by a line break, which is a CRLF sequence
	//	(CR character followed by LF character).
	//
	// RFC 6868 section 3:
	//
	//	When parsing iCalendar or vCard parameter values, the following
	//	apply:
	//
	//	o  the character sequence ^n (U+005E, U+006E) is decoded into an
	//	   appropriate formatted line break according to the type of system
	//	   being used
	//
	//	o  the character sequence ^^ (U+005E, U+005E) is decoded into the ^
	//	   character (U+005E)
	//
	//	o  the character sequence ^' (U+005E, U+0027) is decoded into the "
	//	   character (U+0022)
	calendar, err := ics.ParseCalendarWithOptions(strings.NewReader(request), ics.WithRFC6868Parameters(true))
	if err != nil {
		return "E" + err.Error()
	}
	var rendered strings.Builder
	if err := calendar.SerializeTo(&rendered, ics.WithStandardsSerialization()); err != nil {
		return "E" + err.Error()
	}
	return "O" + rendered.String()
}

func main() {
	reader := bufio.NewReader(os.Stdin)
	writer := bufio.NewWriter(os.Stdout)
	for {
		request, err := reader.ReadString(0)
		if err != nil {
			return
		}
		writer.WriteString(echo(strings.TrimSuffix(request, "\x00")))
		writer.WriteByte(0)
		writer.Flush()
	}
}
