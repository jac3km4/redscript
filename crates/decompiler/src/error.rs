use thiserror::Error;

pub type Result<A, E = Error> = std::result::Result<A, E>;

#[derive(Debug, Error)]
pub enum Error {
    #[error("Detached switch bodies are unsupported")]
    DetachedSwitchBodies,
    #[error("Unexpected end of code")]
    UnexpectedEndOfCode,
    #[error("Missing {1} in the pool at index {0}")]
    MissingPoolItem(u32, &'static str),
    #[error("Missing parameter end instruction")]
    MissingParamEnd,
    #[error("Invalid cast with void return type")]
    VoidCast,
    #[error("Invalid number of arguments for an operator")]
    InvalidOperatorArgs,
    #[error("Invalid enum storage size or values")]
    InvalidEnumStorage,
    #[error("Invalid bytecode offset")]
    InvalidOffset,
    #[error("Cyclic type reference in the pool at index {0}")]
    CyclicType(u32),
    #[error("Unsupported instruction: {0}")]
    UnsupportedInstruction(String),
    #[error("Pool string is owned rather than borrowed")]
    OwnedPoolString,
    #[error("Read error: {0}")]
    ReadFailure(redscript_io::byte::Error),
}

impl From<redscript_io::byte::Error> for Error {
    fn from(err: redscript_io::byte::Error) -> Self {
        Error::ReadFailure(err)
    }
}
