<?php
// Implements the [ref:EchoProtocol].

use Sabre\VObject\Reader;

function echoCalendar(string $request): string
{
    try {
        return 'O' . Reader::read($request)->serialize();
    } catch (\Throwable $e) {
        return 'E' . get_class($e) . ': ' . $e->getMessage();
    }
}

while (($request = stream_get_line(STDIN, PHP_INT_MAX, "\0")) !== false) {
    fwrite(STDOUT, echoCalendar($request) . "\0");
    fflush(STDOUT);
}
