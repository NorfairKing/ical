// Implements the [ref:EchoProtocol].
package main

import (
	"bufio"
	"bytes"
	"errors"
	"fmt"
	"io"
	"os"

	"github.com/emersion/go-ical"
)

func echo(request []byte) []byte {
	decoder := ical.NewDecoder(bytes.NewReader(request))
	calendar, err := decoder.Decode()
	if err != nil {
		return []byte(fmt.Sprintf("E%v", err))
	}
	if _, err := decoder.Decode(); !errors.Is(err, io.EOF) {
		return []byte(fmt.Sprintf("Eexpected one calendar: %v", err))
	}
	var output bytes.Buffer
	output.WriteByte('O')
	if err := ical.NewEncoder(&output).Encode(calendar); err != nil {
		return []byte(fmt.Sprintf("E%v", err))
	}
	return output.Bytes()
}

func main() {
	reader := bufio.NewReader(os.Stdin)
	writer := bufio.NewWriter(os.Stdout)
	for {
		request, err := reader.ReadBytes(0)
		if err != nil {
			return
		}
		writer.Write(echo(bytes.TrimSuffix(request, []byte{0})))
		writer.WriteByte(0)
		writer.Flush()
	}
}
