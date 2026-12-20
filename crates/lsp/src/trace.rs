use std::fs::{File, OpenOptions};
use std::io::{self, BufWriter, Write};
use std::path::Path;
use std::pin::Pin;
use std::sync::{Arc, Mutex};
use std::task::{Context, Poll};
use std::time::{SystemTime, UNIX_EPOCH};

use tokio::io::{AsyncRead, AsyncWrite, ReadBuf};

const HEADER_END: &[u8] = b"\r\n\r\n";

#[derive(Clone, Copy)]
enum Direction {
  ClientToServer,
  ServerToClient,
}

#[derive(Clone)]
pub(crate) struct TraceSink {
  writer: Arc<Mutex<BufWriter<File>>>,
}

impl TraceSink {
  pub(crate) fn open(path: &Path) -> io::Result<Self> {
    let file = OpenOptions::new().create(true).append(true).open(path)?;
    Ok(Self {
      writer: Arc::new(Mutex::new(BufWriter::new(file))),
    })
  }

  fn write_message(&self, direction: Direction, body: &[u8]) {
    let timestamp = SystemTime::now()
      .duration_since(UNIX_EPOCH)
      .unwrap_or_default()
      .as_millis();
    let label = match direction {
      Direction::ClientToServer => "C->S",
      Direction::ServerToClient => "S->C",
    };

    let mut writer = self
      .writer
      .lock()
      .unwrap_or_else(|poisoned| poisoned.into_inner());
    let _ = write!(writer, "{timestamp} {label} ");
    let _ = writer.write_all(body);
    let _ = writer.write_all(b"\n");
    let _ = writer.flush();
  }
}

#[derive(Default)]
struct FrameSplitter {
  buf: Vec<u8>,
}

impl FrameSplitter {
  fn push(&mut self, bytes: &[u8], direction: Direction, sink: &TraceSink) {
    self.buf.extend_from_slice(bytes);

    loop {
      let Some(header_end) = find_bytes(&self.buf, HEADER_END) else {
        break;
      };
      let Some(content_len) = parse_content_length(&self.buf[..header_end]) else {
        self.buf.drain(..header_end + HEADER_END.len());
        continue;
      };
      let body_start = header_end + HEADER_END.len();
      let Some(total) = body_start.checked_add(content_len) else {
        self.buf.clear();
        break;
      };
      if self.buf.len() < total {
        break;
      }

      {
        let body = &self.buf[body_start..total];
        sink.write_message(direction, body);
      }
      self.buf.drain(..total);
    }
  }
}

fn find_bytes(haystack: &[u8], needle: &[u8]) -> Option<usize> {
  haystack
    .windows(needle.len())
    .position(|window| window == needle)
}

fn parse_content_length(header: &[u8]) -> Option<usize> {
  let header = std::str::from_utf8(header).ok()?;
  for line in header.split("\r\n") {
    if let Some((name, value)) = line.split_once(':')
      && name.eq_ignore_ascii_case("content-length")
    {
      return value.trim().parse().ok();
    }
  }
  None
}

pub(crate) struct TraceReader<R> {
  inner: R,
  splitter: FrameSplitter,
  sink: Option<TraceSink>,
}

impl<R> TraceReader<R> {
  pub(crate) fn new(inner: R, sink: Option<TraceSink>) -> Self {
    Self {
      inner,
      splitter: FrameSplitter::default(),
      sink,
    }
  }
}

impl<R: AsyncRead + Unpin> AsyncRead for TraceReader<R> {
  fn poll_read(
    self: Pin<&mut Self>,
    cx: &mut Context<'_>,
    buf: &mut ReadBuf<'_>,
  ) -> Poll<io::Result<()>> {
    let this = self.get_mut();
    let before = buf.filled().len();

    match Pin::new(&mut this.inner).poll_read(cx, buf) {
      Poll::Ready(Ok(())) => {
        let new_bytes = &buf.filled()[before..];
        if !new_bytes.is_empty()
          && let Some(sink) = &this.sink
        {
          this
            .splitter
            .push(new_bytes, Direction::ClientToServer, sink);
        }
        Poll::Ready(Ok(()))
      }
      other => other,
    }
  }
}

pub(crate) struct TraceWriter<W> {
  inner: W,
  splitter: FrameSplitter,
  sink: Option<TraceSink>,
}

impl<W> TraceWriter<W> {
  pub(crate) fn new(inner: W, sink: Option<TraceSink>) -> Self {
    Self {
      inner,
      splitter: FrameSplitter::default(),
      sink,
    }
  }
}

impl<W: AsyncWrite + Unpin> AsyncWrite for TraceWriter<W> {
  fn poll_write(
    self: Pin<&mut Self>,
    cx: &mut Context<'_>,
    buf: &[u8],
  ) -> Poll<io::Result<usize>> {
    let this = self.get_mut();

    match Pin::new(&mut this.inner).poll_write(cx, buf) {
      Poll::Ready(Ok(written)) => {
        if written > 0
          && let Some(sink) = &this.sink
        {
          this
            .splitter
            .push(&buf[..written], Direction::ServerToClient, sink);
        }
        Poll::Ready(Ok(written))
      }
      other => other,
    }
  }

  fn poll_flush(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<io::Result<()>> {
    Pin::new(&mut self.get_mut().inner).poll_flush(cx)
  }

  fn poll_shutdown(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<io::Result<()>> {
    Pin::new(&mut self.get_mut().inner).poll_shutdown(cx)
  }
}

#[cfg(test)]
mod tests {
  use super::*;

  fn frame(body: &[u8]) -> Vec<u8> {
    let mut frame = format!("Content-Length: {}\r\n\r\n", body.len()).into_bytes();
    frame.extend_from_slice(body);
    frame
  }

  #[test]
  fn dumps_frames_split_across_reads() {
    let dir = tempfile::tempdir().expect("tempdir");
    let path = dir.path().join("trace.log");
    let sink = TraceSink::open(&path).expect("open trace");

    let first = br#"{"jsonrpc":"2.0","id":1}"#;
    let second = br#"{"jsonrpc":"2.0","result":null}"#;
    let first_frame = frame(first);
    let cut = first_frame.len() - 3;

    let mut client_splitter = FrameSplitter::default();
    client_splitter.push(&first_frame[..cut], Direction::ClientToServer, &sink);
    client_splitter.push(&first_frame[cut..], Direction::ClientToServer, &sink);

    let mut server_splitter = FrameSplitter::default();
    server_splitter.push(&frame(second), Direction::ServerToClient, &sink);
    drop(sink);

    let content = std::fs::read_to_string(&path).expect("read trace");
    let mut lines = content.lines();
    let first_line = lines.next().expect("first trace line");
    assert!(first_line.contains(" C->S "));
    assert!(first_line.ends_with(std::str::from_utf8(first).unwrap()));

    let second_line = lines.next().expect("second trace line");
    assert!(second_line.contains(" S->C "));
    assert!(second_line.ends_with(std::str::from_utf8(second).unwrap()));
    assert!(lines.next().is_none());
  }
}
