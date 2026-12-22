use crate::buffer::Buffer;
use crate::SYN;

/// The bytes between two SYNs did not fit into `MAX_TELEGRAM`.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Overflow;

/// Splits the byte stream from the bus at the SYN bytes.
pub struct Framer {
    buffer: Buffer,
    synced: bool,
    overflow: bool,
    complete: bool,
}

impl Framer {
    pub const fn new() -> Self {
        Framer {
            buffer: Buffer::new(),
            synced: false,
            overflow: false,
            complete: false,
        }
    }

    /// Returns the bytes between two SYNs once they are complete. Bytes
    /// before the first SYN are skipped.
    pub fn push(&mut self, byte: u8) -> Option<Result<&[u8], Overflow>> {
        if self.complete {
            self.buffer.clear();
            self.overflow = false;
            self.complete = false;
        }
        if byte != SYN {
            if self.synced && !self.buffer.push(byte) {
                self.overflow = true;
            }
            return None;
        }
        self.synced = true;
        self.complete = true;
        if self.overflow {
            Some(Err(Overflow))
        } else if self.buffer.is_empty() {
            None
        } else {
            Some(Ok(&self.buffer))
        }
    }
}

impl Default for Framer {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::MAX_TELEGRAM;

    fn frames(data: &[u8]) -> Vec<Result<Vec<u8>, Overflow>> {
        let mut framer = Framer::new();
        data.iter()
            .filter_map(|b| framer.push(*b).map(|r| r.map(|f| f.to_vec())))
            .collect()
    }

    #[test]
    fn splits_at_syn() {
        assert_eq!(
            frames(&[1, 2, SYN, SYN, 3, 4, SYN, 5, SYN, SYN, 6]),
            vec![Ok(vec![3, 4]), Ok(vec![5])]
        );
    }

    #[test]
    fn recovers_after_overflow() {
        let mut data = vec![SYN];
        data.extend(vec![1; MAX_TELEGRAM]);
        data.push(SYN);
        data.extend(vec![2; MAX_TELEGRAM + 1]);
        data.extend(&[SYN, 3, SYN]);
        assert_eq!(
            frames(&data),
            vec![Ok(vec![1; MAX_TELEGRAM]), Err(Overflow), Ok(vec![3])]
        );
    }
}
