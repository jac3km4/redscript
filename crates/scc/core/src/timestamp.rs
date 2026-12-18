use std::io::{Seek, Write};
use std::time::SystemTime;
use std::{fs, io};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CompileTimestamp {
    nanos: u128,
}

impl CompileTimestamp {
    pub fn read<R: io::Read + io::Seek>(input: &mut R) -> io::Result<Option<Self>> {
        let len = input.seek(io::SeekFrom::End(0))?;
        if len != 16 {
            if len != 0 {
                log::warn!("ignoring malformed timestamp file of {len} bytes");
            }
            return Ok(None);
        }
        input.rewind()?;

        let mut buf: [u8; 16] = [0; 16];
        input.read_exact(&mut buf)?;

        let nanos = u128::from_le_bytes(buf);
        Ok(Some(Self { nanos }))
    }

    pub fn write(&self, output: &mut fs::File) -> io::Result<()> {
        output.set_len(0)?;
        output.rewind()?;
        output.write_all(&self.nanos.to_le_bytes())?;
        Ok(())
    }
}

impl TryFrom<&fs::Metadata> for CompileTimestamp {
    type Error = io::Error;

    fn try_from(metadata: &fs::Metadata) -> io::Result<Self> {
        let nanos = metadata
            .modified()?
            .duration_since(SystemTime::UNIX_EPOCH)
            .map_err(|err| io::Error::new(io::ErrorKind::InvalidData, err))?
            .as_nanos();
        Ok(Self { nanos })
    }
}

#[cfg(test)]
mod tests {
    use std::io::Cursor;

    use super::*;
    use crate::test_support::TempDir;

    #[test]
    fn ignores_empty_and_truncated_timestamps() {
        assert_eq!(
            CompileTimestamp::read(&mut Cursor::new(Vec::new())).unwrap(),
            None
        );
        assert_eq!(
            CompileTimestamp::read(&mut Cursor::new(vec![0; 15])).unwrap(),
            None
        );

        let expected = CompileTimestamp { nanos: 42 };
        assert_eq!(
            CompileTimestamp::read(&mut Cursor::new(42u128.to_le_bytes().to_vec())).unwrap(),
            Some(expected)
        );
    }

    #[test]
    fn write_truncates_and_roundtrips() {
        let dir = TempDir::new("timestamp");
        let path = dir.path().join("timestamp");
        fs::write(&path, [0xAB; 40]).unwrap();
        let mut file = fs::OpenOptions::new()
            .read(true)
            .write(true)
            .open(&path)
            .unwrap();
        let timestamp = CompileTimestamp { nanos: 12345 };
        timestamp.write(&mut file).unwrap();
        drop(file);

        assert_eq!(fs::metadata(&path).unwrap().len(), 16);
        let mut file = fs::File::open(&path).unwrap();
        assert_eq!(CompileTimestamp::read(&mut file).unwrap(), Some(timestamp));
    }
}
