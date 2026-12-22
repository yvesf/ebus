use crate::MAX_TELEGRAM;
use core::fmt;
use core::ops::Deref;

/// Fixed-size byte buffer, large enough for any part of a telegram.
#[derive(Clone)]
pub struct Buffer {
    data: [u8; MAX_TELEGRAM],
    len: usize,
}

impl Buffer {
    pub const fn new() -> Self {
        Buffer {
            data: [0; MAX_TELEGRAM],
            len: 0,
        }
    }

    /// Returns false if the buffer is full.
    pub fn push(&mut self, byte: u8) -> bool {
        match self.data.get_mut(self.len) {
            Some(slot) => {
                *slot = byte;
                self.len += 1;
                true
            }
            None => false,
        }
    }

    pub fn clear(&mut self) {
        self.len = 0;
    }
}

impl Deref for Buffer {
    type Target = [u8];

    fn deref(&self) -> &[u8] {
        &self.data[..self.len]
    }
}

impl fmt::Debug for Buffer {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&**self, f)
    }
}
