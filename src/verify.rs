//! Check rewrites against the source, to copy the source where they differ.

use super::*;

/// The source of `range` without the block quote markers and list indentation
/// of its containers on continuation lines.
pub(crate) fn lines_wo_container(input: &str, range: &Range<usize>) -> String {
    let line_start = input[..range.start].rfind('\n').map_or(0, |i| i + 1);
    let prefix = &input[line_start..range.start];
    let n_quotes = prefix.matches('>').count();
    let n_indent = strip_quote_markers(prefix, n_quotes).len();
    let mut result = String::with_capacity(range.len());
    for (i, line) in input[range.clone()].trim_end().split('\n').enumerate() {
        if i == 0 {
            result.push_str(line);
            continue;
        }
        let line = strip_quote_markers(line, n_quotes);
        let n_stripped = line
            .bytes()
            .take(n_indent)
            .take_while(|b| matches!(b, b' ' | b'\t'))
            .count();
        result.push('\n');
        result.push_str(&line[n_stripped..]);
    }
    result
}

/// [`lines_wo_container`] without any indentation, for blocks where it does
/// not count.
pub(crate) fn lines_wo_indentation(input: &str, range: &Range<usize>) -> String {
    lines_wo_container(input, range)
        .split('\n')
        .map(|line| line.trim_start_matches([' ', '\t']))
        .join("\n")
}

fn strip_quote_markers(mut line: &str, n_quotes: usize) -> &str {
    for _ in 0..n_quotes {
        let Some(rest) = line.trim_start_matches(' ').strip_prefix('>') else {
            break;
        };
        line = rest.strip_prefix(' ').unwrap_or(rest);
    }
    line
}

/// Whether `a` and `b` hold the same letters and digits and parse alike.
pub(crate) fn same_content(a: &str, b: &str) -> bool {
    let characters = |s: &str| {
        s.chars()
            .filter(|c| c.is_alphanumeric())
            .collect::<String>()
    };
    characters(a) == characters(b) && events(a) == events(b)
}

/// Events of `markdown`, with neighboring texts merged.
fn events(markdown: &str) -> Vec<Event<'_>> {
    let mut result: Vec<Event> = Vec::new();
    for event in Parser::new_ext(markdown, parser_options()) {
        match (result.last_mut(), event) {
            (Some(Event::Text(text)), Event::Text(next)) => *text = format!("{text}{next}").into(),
            (_, event) => result.push(event),
        }
    }
    result
}

/// All extensions except smart punctuation.
pub(crate) fn parser_options() -> Options {
    Options::all() - Options::ENABLE_SMART_PUNCTUATION
}

/// Whether `tail`, e.g. `](url "title")`, gives a link this `url` and `title`.
pub(crate) fn is_link_tail(tail: &str, url: &str, title: &str) -> bool {
    let link = format!("[a{tail}");
    Parser::new_ext(&link, parser_options()).any(|event| {
        matches!(
            event,
            Event::Start(Tag::Link { dest_url, title: t, .. })
                if dest_url.as_ref() == url && t.as_ref() == title
        )
    })
}

/// Text of each link reference definition, including repeated ones which the
/// parser ignores, the last in the file first.
pub(crate) fn reference_definitions(input: &str) -> Vec<(String, Range<usize>)> {
    let mut definitions: Vec<(String, Range<usize>)> = Vec::new();
    let mut remaining = input.to_owned();
    loop {
        let parser = Parser::new_ext(&remaining, parser_options());
        let found = parser
            .reference_definitions()
            .iter()
            .map(|(label, definition)| {
                let span = definition.span.clone();
                let title = definition.title.as_deref();
                let text = rewrite_definition(input, &span, label, &definition.dest, title);
                (text, span)
            })
            .collect::<Vec<_>>();
        if found.is_empty() {
            break;
        }
        // Blank them out to find the definitions they shadow.
        let mut bytes = std::mem::take(&mut remaining).into_bytes();
        for (_, span) in &found {
            for byte in &mut bytes[span.clone()] {
                if *byte != b'\n' {
                    *byte = b' ';
                }
            }
        }
        remaining = String::from_utf8(bytes).expect("replaced whole spans with spaces");
        definitions.extend(found);
    }
    definitions.sort_by_key(|(_, span)| std::cmp::Reverse(span.start));
    definitions
}

/// Normalize a definition on one line, or copy it if that would change it.
fn rewrite_definition(
    input: &str,
    span: &Range<usize>,
    label: &str,
    dest: &str,
    title: Option<&str>,
) -> String {
    let source = lines_wo_indentation(input, span);
    let recovered = links::recover_escaped_link_destination_and_title(
        &input[span.clone()],
        label,
        title.is_some(),
    );
    if let Some((url, recovered_title)) = recovered {
        let url = links::format_link_url(&url, true);
        let label = label.trim();
        let text = match recovered_title {
            Some((t, ')')) => format!("[{label}]: {url} ({t})"),
            Some((t, quote)) => format!("[{label}]: {url} {quote}{t}{quote}"),
            None => format!("[{label}]: {url}"),
        };
        let is_same = {
            let parser = Parser::new_ext(&text, parser_options());
            let definitions = parser.reference_definitions();
            definitions.get(label).is_some_and(|d| {
                d.dest.as_ref() == dest && d.title.as_deref() == title && d.span.len() == text.len()
            })
        };
        let characters = |s: &str| {
            s.chars()
                .filter(|c| c.is_alphanumeric())
                .collect::<String>()
        };
        if is_same && characters(&text) == characters(&source) {
            return text;
        }
    }
    source
}
