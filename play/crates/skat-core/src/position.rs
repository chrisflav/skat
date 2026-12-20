//! Seat positions at the table, relative to the dealer.

use std::fmt;

/// Forehand (Vorhand) leads to the first trick. Play goes clockwise:
/// Forehand → Middlehand → Rearhand → Forehand.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
#[repr(u8)]
pub enum Position {
    Forehand = 0,
    Middlehand = 1,
    Rearhand = 2,
}

impl Position {
    pub const ALL: [Position; 3] = [Position::Forehand, Position::Middlehand, Position::Rearhand];

    #[inline]
    pub const fn index(self) -> usize {
        self as usize
    }

    /// Panics if `i >= 3`.
    #[inline]
    pub const fn from_index(i: usize) -> Position {
        Self::ALL[i]
    }

    /// The player who plays after this one.
    #[inline]
    pub const fn next(self) -> Position {
        self.offset(1)
    }

    /// The player `n` seats after this one.
    #[inline]
    pub const fn offset(self, n: usize) -> Position {
        Self::ALL[(self as usize + n) % 3]
    }

    pub const fn short(self) -> &'static str {
        match self {
            Position::Forehand => "FH",
            Position::Middlehand => "MH",
            Position::Rearhand => "RH",
        }
    }
}

impl fmt::Display for Position {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let name = match self {
            Position::Forehand => "Forehand",
            Position::Middlehand => "Middlehand",
            Position::Rearhand => "Rearhand",
        };
        f.write_str(name)
    }
}
