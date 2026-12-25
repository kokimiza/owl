//! 起動のたびに作る一回限りの値（設計書 9.9.3）。

use std::fmt;

use zeroize::Zeroize;

use super::TOKEN_LEN;

/// owl が起動のたびに作り、標準入力で渡す一回限りの値。手放すときに消す。
pub struct SessionToken(pub(super) [u8; TOKEN_LEN]);

impl SessionToken {
    /// 16 進の文字列（64 文字）から読む。
    #[must_use]
    pub fn from_hex(hex: &str) -> Option<Self> {
        let digits = hex.as_bytes();
        if digits.len() != 2 * TOKEN_LEN {
            return None;
        }
        let mut token = Self([0; TOKEN_LEN]);
        let (pairs, _rest) = digits.as_chunks::<2>();
        for (byte, &[high, low]) in token.0.iter_mut().zip(pairs) {
            *byte = nibble(high)? << 4 | nibble(low)?;
        }
        Some(token)
    }
}

fn nibble(digit: u8) -> Option<u8> {
    char::from(digit)
        .to_digit(16)
        .and_then(|d| u8::try_from(d).ok())
}

impl Drop for SessionToken {
    fn drop(&mut self) {
        self.0.zeroize();
    }
}

impl fmt::Debug for SessionToken {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("SessionToken(..)")
    }
}
