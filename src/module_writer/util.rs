use std::io::Error as IoError;
use std::io::Write;
use std::path::Path;

use anyhow::Result;
use base64::Engine as _;
use base64::engine::general_purpose::URL_SAFE_NO_PAD;
use sha2::Digest as _;
use sha2::Sha256;

/// Write beside the destination so `finish` can publish the archive atomically.
pub(super) fn archive_tempfile(out_dir: &Path) -> Result<tempfile::NamedTempFile, IoError> {
    let builder = &mut tempfile::Builder::new();
    // Match `File::create` and let the umask apply instead of forcing 0o600.
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt as _;
        builder.permissions(std::fs::Permissions::from_mode(0o666));
    }
    builder.tempfile_in(out_dir)
}

pub(super) struct StreamSha256<'a, W> {
    hasher: Sha256,
    inner: &'a mut W,
    bytes_written: u64,
}

impl<'a, W> StreamSha256<'a, W>
where
    W: Write,
{
    pub(super) fn new(inner: &'a mut W) -> Self {
        Self {
            hasher: Sha256::new(),
            inner,
            bytes_written: 0,
        }
    }

    pub(super) fn finalize(self) -> Result<(String, u64)> {
        self.inner.flush()?;
        let hash = URL_SAFE_NO_PAD.encode(self.hasher.finalize());
        Ok((hash, self.bytes_written))
    }
}

impl<'a, W> Write for StreamSha256<'a, W>
where
    W: Write,
{
    fn write(&mut self, buf: &[u8]) -> Result<usize, IoError> {
        let written = self.inner.write(buf)?;
        self.hasher.update(&buf[..written]);
        self.bytes_written += written as u64;
        Ok(written)
    }

    fn flush(&mut self) -> Result<(), IoError> {
        self.inner.flush()
    }
}
