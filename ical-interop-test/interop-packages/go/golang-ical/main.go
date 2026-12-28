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
	// The library follows RFC 5545 and RFC 6868 only when asked to.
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
