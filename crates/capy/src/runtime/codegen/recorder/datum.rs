//! The datums of the recording wire, written as Scheme text. A frame is a four-byte big-endian
//! length and a datum in its written form, the same framing the analysis workers use.

use std::fmt::Write;

pub(crate) enum Datum {
    Int(i64),
    Bool(bool),
    Str(String),
    Sym(&'static str),
    List(Vec<Datum>),
    Vector(Vec<Datum>),
    Pair(Box<(Datum, Datum)>),
    /// Bytes as a lowercase hexadecimal string.
    Bytes(Vec<u8>),
}

impl Datum {
    pub(crate) fn str(text: impl Into<String>) -> Datum {
        Datum::Str(text.into())
    }

    pub(crate) fn int(value: impl TryInto<i64>) -> Datum {
        Datum::Int(value.try_into().unwrap_or(i64::MAX))
    }

    pub(crate) fn opt(value: Option<Datum>) -> Datum {
        value.unwrap_or(Datum::Bool(false))
    }

    /// An association list from `(key, value)` pairs.
    pub(crate) fn alist(fields: Vec<(&'static str, Datum)>) -> Datum {
        Datum::List(
            fields
                .into_iter()
                .map(|(key, value)| Datum::Pair(Box::new((Datum::Sym(key), value))))
                .collect(),
        )
    }

    pub(crate) fn write(&self, out: &mut String) {
        match self {
            Datum::Int(value) => {
                let _ = write!(out, "{value}");
            }
            Datum::Bool(true) => out.push_str("#t"),
            Datum::Bool(false) => out.push_str("#f"),
            Datum::Str(text) => write_string(out, text),
            Datum::Sym(name) => out.push_str(name),
            Datum::List(items) => write_sequence(out, "(", items),
            Datum::Vector(items) => write_sequence(out, "#(", items),
            Datum::Pair(pair) => {
                out.push('(');
                pair.0.write(out);
                out.push_str(" . ");
                pair.1.write(out);
                out.push(')');
            }
            Datum::Bytes(bytes) => {
                out.push('"');
                for byte in bytes {
                    let _ = write!(out, "{byte:02x}");
                }
                out.push('"');
            }
        }
    }

    /// The frame for this datum: its length, then its text.
    pub(crate) fn frame(&self) -> Vec<u8> {
        let mut text = String::new();
        self.write(&mut text);
        let mut frame = Vec::with_capacity(4 + text.len());
        frame.extend_from_slice(&(text.len() as u32).to_be_bytes());
        frame.extend_from_slice(text.as_bytes());
        frame
    }
}

fn write_sequence(out: &mut String, open: &str, items: &[Datum]) {
    out.push_str(open);
    for (index, item) in items.iter().enumerate() {
        if index > 0 {
            out.push(' ');
        }
        item.write(out);
    }
    out.push(')');
}

fn write_string(out: &mut String, text: &str) {
    out.push('"');
    for c in text.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            c if c.is_control() => {
                let _ = write!(out, "\\x{:x};", c as u32);
            }
            c => out.push(c),
        }
    }
    out.push('"');
}

impl From<usize> for Datum {
    fn from(value: usize) -> Datum {
        Datum::int(value)
    }
}

impl From<u32> for Datum {
    fn from(value: u32) -> Datum {
        Datum::Int(i64::from(value))
    }
}

impl From<u64> for Datum {
    fn from(value: u64) -> Datum {
        Datum::int(value)
    }
}

impl From<&str> for Datum {
    fn from(value: &str) -> Datum {
        Datum::Str(value.to_string())
    }
}

impl From<String> for Datum {
    fn from(value: String) -> Datum {
        Datum::Str(value)
    }
}

impl From<bool> for Datum {
    fn from(value: bool) -> Datum {
        Datum::Bool(value)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn writes_nested_datums() {
        let datum = Datum::List(vec![
            Datum::Sym("remark"),
            Datum::int(3),
            Datum::str("a \"b\"\n"),
            Datum::alist(vec![("n", Datum::int(1)), ("flag", Datum::Bool(false))]),
            Datum::Vector(vec![Datum::Bytes(vec![0, 255])]),
        ]);
        let mut text = String::new();
        datum.write(&mut text);
        assert_eq!(
            text,
            r#"(remark 3 "a \"b\"\n" ((n . 1) (flag . #f)) #("00ff"))"#
        );
    }

    #[test]
    fn frames_carry_a_big_endian_length() {
        let frame = Datum::List(vec![Datum::Sym("a")]).frame();
        assert_eq!(&frame[..4], &[0, 0, 0, 3]);
        assert_eq!(&frame[4..], b"(a)");
    }
}
