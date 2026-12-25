//! 長さを前置したメッセージの読み書き（設計書 9.9.3）。

use std::io;

use tokio::io::{AsyncRead, AsyncReadExt, AsyncWrite, AsyncWriteExt};
use zeroize::Zeroize;

use super::{IpcError, MAX_MESSAGE};

/// 長さを前置したメッセージを一つ読む。区切りで終われば `None`。
///
/// # Errors
///
/// 読み込みに失敗したとき、最大長を超えるとき、途中で終わったとき。
pub async fn read_frame<R: AsyncRead + Unpin>(reader: &mut R) -> Result<Option<Vec<u8>>, IpcError> {
    let mut length = [0_u8; 4];
    let mut filled = 0;
    while filled < length.len() {
        let read = reader
            .read(length.get_mut(filled..).unwrap_or_default())
            .await?;
        if read == 0 {
            return if filled == 0 {
                Ok(None)
            } else {
                Err(IpcError::Io(io::ErrorKind::UnexpectedEof))
            };
        }
        filled += read;
    }
    let length = usize::try_from(u32::from_be_bytes(length)).map_err(|_| IpcError::TooLarge)?;
    if length > MAX_MESSAGE {
        return Err(IpcError::TooLarge);
    }
    let mut message = vec![0_u8; length];
    let _read = reader.read_exact(&mut message).await?;
    Ok(Some(message))
}

/// 長さを前置してメッセージを書き、書いた領域を消す。
///
/// # Errors
///
/// 書き込みに失敗したとき、最大長を超えるとき。
pub async fn write_frame<W: AsyncWrite + Unpin>(
    writer: &mut W,
    mut message: Vec<u8>,
) -> Result<(), IpcError> {
    let written = write_framed(writer, &message).await;
    message.zeroize();
    written
}

async fn write_framed<W: AsyncWrite + Unpin>(
    writer: &mut W,
    message: &[u8],
) -> Result<(), IpcError> {
    if message.len() > MAX_MESSAGE {
        return Err(IpcError::TooLarge);
    }
    let length = u32::try_from(message.len()).map_err(|_| IpcError::TooLarge)?;
    writer.write_all(&length.to_be_bytes()).await?;
    writer.write_all(message).await?;
    writer.flush().await?;
    Ok(())
}
