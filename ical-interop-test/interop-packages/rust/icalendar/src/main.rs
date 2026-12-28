// Implements the [ref:EchoProtocol].
use std::io::{BufRead, Write};

fn echo(request: &[u8]) -> Vec<u8> {
    let text = match std::str::from_utf8(request) {
        Ok(text) => text,
        Err(e) => return format!("E{e}").into_bytes(),
    };
    match text.parse::<icalendar::Calendar>() {
        Ok(calendar) => format!("O{calendar}").into_bytes(),
        Err(e) => format!("E{e}").into_bytes(),
    }
}

fn main() {
    let stdin = std::io::stdin();
    let mut stdout = std::io::stdout();
    let mut input = stdin.lock();
    let mut request = Vec::new();
    loop {
        request.clear();
        match input.read_until(0, &mut request) {
            Ok(0) => break,
            Ok(_) => {
                if request.last() == Some(&0) {
                    request.pop();
                }
                let mut response = echo(&request);
                response.push(0);
                stdout.write_all(&response).unwrap();
                stdout.flush().unwrap();
            }
            Err(_) => break,
        }
    }
}
