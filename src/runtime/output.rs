//! The output sink: where `print` and `println` write (reference §7.1, §9).
//!
//! A script has no other way to produce output. The host chooses the sink:
//! the CLI writes to stdout, and an embedding host can collect the text.

/// Receives the text that a script prints.
///
/// The engine calls [`write`](OutputSink::write) once per `print` or
/// `println` call, in order, from the thread that called
/// [`run`](super::run). Text already written stays written if the run
/// later fails (§10).
///
/// ```
/// use poo::runtime::OutputSink;
///
/// let mut collected = String::new();
/// collected.write("hello");
/// collected.write(" world\n");
/// assert_eq!(collected, "hello world\n");
/// ```
pub trait OutputSink {
    /// Writes `text`, which is never empty.
    fn write(&mut self, text: &str);
}

/// Collects the output as text.
impl OutputSink for String {
    fn write(&mut self, text: &str) {
        self.push_str(text);
    }
}

/// Collects the output as UTF-8 bytes.
impl OutputSink for Vec<u8> {
    fn write(&mut self, text: &str) {
        self.extend_from_slice(text.as_bytes());
    }
}
