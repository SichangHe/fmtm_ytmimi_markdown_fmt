//! List marker types.
use super::*;

// Including all these spaces might be overkill, but it probably doesn't hurt.
// In practice we'll see far fewer digits in an ordered list.
//
// <https://github.github.com/gfm/#list-items> mentions that:
//
//     An ordered list marker is a sequence of 1–9 arabic digits (0-9), followed by either a .
//     character or a ) character. (The reason for the length limit is that with 10 digits we
//     start seeing integer overflows in some browsers.)
//
#[rustfmt::skip] // RustFmt chocks on this.
const LIST_INDENTATION: &str = "                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                ";
const ZERO_PADDING: &str = "00000000000000000000";

/// Marker for the beginning of a list, e.g., `1.` or `*`.
#[derive(Debug, PartialEq, Eq)]
pub enum ListMarker {
    /// An ordered list marker, e.g., `8.` or `013)`.
    Ordered {
        /// Number of `0` padding before the number.
        zero_padding: usize,
        /// The number part of the marker.
        number: usize,
        /// The marker symble.
        marker: OrderedListMarker,
    },
    /// An unordered list marker, e.g., `+` or `-`.
    Unordered(UnorderedListMarker),
}

impl std::default::Default for ListMarker {
    fn default() -> Self {
        ListMarker::Unordered(UnorderedListMarker::Asterisk)
    }
}

impl ListMarker {
    /// Change to another marker of the same kind, to start a separate list.
    pub(super) fn switch_marker(&mut self) {
        match self {
            Self::Ordered { marker, .. } => {
                *marker = match marker {
                    OrderedListMarker::Period => OrderedListMarker::Parenthesis,
                    OrderedListMarker::Parenthesis => OrderedListMarker::Period,
                }
            }
            Self::Unordered(marker) => {
                // Unlike `*`, `+` never forms a thematic break or emphasis.
                *marker = match marker {
                    UnorderedListMarker::Hyphen => UnorderedListMarker::Plus,
                    _ => UnorderedListMarker::Hyphen,
                }
            }
        }
    }

    pub(super) fn indentation(&self) -> Cow<'static, str> {
        let indent_index = self.indentation_len();

        if indent_index <= LIST_INDENTATION.len() {
            Cow::from(&LIST_INDENTATION[..indent_index])
        } else {
            // I think it would be extreamly rare to hit his case
            Cow::from(" ".repeat(indent_index))
        }
    }

    pub(super) fn marker_char(&self) -> char {
        match self {
            Self::Ordered { marker, .. } => marker.into(),
            Self::Unordered(marker) => marker.into(),
        }
    }

    pub(super) fn zero_padding(&self) -> &'static str {
        match self {
            Self::Ordered { zero_padding, .. } => &ZERO_PADDING[..*zero_padding],
            Self::Unordered(_) => "",
        }
    }

    fn indentation_len(&self) -> usize {
        match self {
            Self::Ordered {
                zero_padding,
                number,
                ..
            } => {
                let char_len = number.checked_ilog10().unwrap_or(0) + 1;
                // + 2 to for '. '
                zero_padding + (char_len + 2) as usize
            }
            Self::Unordered(_) => 2,
        }
    }
}

/// Marker symbol after the number for ordered lists.
#[derive(Debug, PartialEq, Eq, Clone)]
pub enum OrderedListMarker {
    /// `.`.
    Period,
    /// `)`.
    Parenthesis,
}

impl From<&OrderedListMarker> for char {
    fn from(value: &OrderedListMarker) -> Self {
        match value {
            OrderedListMarker::Period => '.',
            OrderedListMarker::Parenthesis => ')',
        }
    }
}

/// Invalid character encountered when parsing a list marker.
#[repr(transparent)]
#[derive(Debug, PartialEq, Eq)]
pub struct InvalidMarker(char);

impl TryFrom<char> for OrderedListMarker {
    type Error = InvalidMarker;

    fn try_from(value: char) -> Result<Self, Self::Error> {
        match value {
            '.' => Ok(OrderedListMarker::Period),
            ')' => Ok(OrderedListMarker::Parenthesis),
            _ => Err(InvalidMarker(value)),
        }
    }
}

/// Marker symbol for unordered lists.
#[derive(Debug, PartialEq, Eq, Clone)]
pub enum UnorderedListMarker {
    /// `*`.
    Asterisk,
    /// `+`.
    Plus,
    /// `-`.
    Hyphen,
}

impl From<&UnorderedListMarker> for char {
    fn from(value: &UnorderedListMarker) -> Self {
        match value {
            UnorderedListMarker::Asterisk => '*',
            UnorderedListMarker::Plus => '+',
            UnorderedListMarker::Hyphen => '-',
        }
    }
}

impl TryFrom<char> for UnorderedListMarker {
    type Error = InvalidMarker;

    fn try_from(value: char) -> Result<Self, Self::Error> {
        match value {
            '*' => Ok(UnorderedListMarker::Asterisk),
            '+' => Ok(UnorderedListMarker::Plus),
            '-' => Ok(UnorderedListMarker::Hyphen),
            _ => Err(InvalidMarker(value)),
        }
    }
}

/// Some error occured when parsing a ListMarker from a &str
#[derive(Debug, PartialEq, Eq)]
pub enum ParseListMarkerError {
    /// Did not contain the correct list markers.
    NoMarkers,
    /// Invalid char where a list marker was expected
    InvalidMarker(InvalidMarker),
    /// Failed to parse an integer for ordered lists
    ParseIntError(ParseIntError),
}

impl From<InvalidMarker> for ParseListMarkerError {
    fn from(value: InvalidMarker) -> Self {
        Self::InvalidMarker(value)
    }
}

impl From<ParseIntError> for ParseListMarkerError {
    fn from(value: ParseIntError) -> Self {
        Self::ParseIntError(value)
    }
}

impl std::str::FromStr for ListMarker {
    type Err = ParseListMarkerError;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        let s = s.trim();
        if s.is_empty() {
            return Err(ParseListMarkerError::NoMarkers);
        }

        if let Some(c @ ('*' | '+' | '-')) = s.chars().next() {
            return Ok(ListMarker::Unordered(c.try_into()?));
        }

        let Some((offset, marker)) = s.char_indices().find(|(_, c)| matches!(c, '.' | ')')) else {
            return Err(ParseListMarkerError::NoMarkers);
        };

        let number: usize = s[..offset].parse()?;
        let zero_padding = if number != 0 {
            s[..offset].chars().take_while(|b| *b == '0').count()
        } else {
            0
        };

        Ok(ListMarker::Ordered {
            zero_padding,
            number,
            marker: marker.try_into()?,
        })
    }
}

#[cfg(test)]
mod test {
    use super::*;

    macro_rules! check_unordered_list {
        ($string:literal, marker=$m:ident) => {
            assert_eq!(
                ListMarker::from_str($string),
                Ok(ListMarker::Unordered(UnorderedListMarker::$m))
            );
        };
    }

    #[test]
    fn parse_unordered_lists() {
        check_unordered_list!(" *", marker = Asterisk);
        check_unordered_list!(" +", marker = Plus);
        check_unordered_list!(" -", marker = Hyphen);
        check_unordered_list!("*", marker = Asterisk);
        check_unordered_list!("+", marker = Plus);
        check_unordered_list!("-", marker = Hyphen);
        check_unordered_list!("* foo", marker = Asterisk);
        check_unordered_list!("+ foo", marker = Plus);
        check_unordered_list!("- foo", marker = Hyphen);
        check_unordered_list!("* # Bar", marker = Asterisk);
        check_unordered_list!("+ # Bar", marker = Plus);
        check_unordered_list!("- # Bar", marker = Hyphen);
    }

    macro_rules! check_ordered_list {
        ($string:literal, number=$n:literal, padding=$p:literal, marker=$m:ident) => {
            assert_eq!(
                ListMarker::from_str($string),
                Ok(ListMarker::Ordered {
                    zero_padding: $p,
                    number: $n,
                    marker: OrderedListMarker::$m
                })
            );
        };
    }

    #[test]
    fn parse_ordered_lists() {
        check_ordered_list!("1.", number = 1, padding = 0, marker = Period);
        check_ordered_list!("1)", number = 1, padding = 0, marker = Parenthesis);
        check_ordered_list!("20.", number = 20, padding = 0, marker = Period);
        check_ordered_list!("20)", number = 20, padding = 0, marker = Parenthesis);
        check_ordered_list!("003.", number = 3, padding = 2, marker = Period);
        check_ordered_list!("003)", number = 3, padding = 2, marker = Parenthesis);
    }
}
