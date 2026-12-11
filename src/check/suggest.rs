//! Near-miss suggestions for misspelled names, such as `totl` for `total`.

/// The most edits a suggestion may be away from the name as written.
const MAX_EDITS: usize = 2;

/// Names longer than this get no suggestion, which bounds the work.
const MAX_NAME_CHARS: usize = 64;

/// The candidate closest to `name`, if one is close enough: at most one edit
/// for every three chars of `name`, between one and two edits, and fewer
/// edits than `name` has chars, so `cbrt` is not "corrected" to `sqrt` nor
/// `x` to `y`. An edit inserts, deletes or replaces a char, or swaps two
/// adjacent ones.
///
/// Ties go to the alphabetically first candidate, so the result does not
/// depend on the order of `candidates`. The work per candidate is bounded by
/// the length of `name`, however long the candidate is.
pub(super) fn near_miss<'n>(
    name: &str,
    candidates: impl IntoIterator<Item = &'n str>,
) -> Option<&'n str> {
    if name.chars().nth(MAX_NAME_CHARS).is_some() {
        return None;
    }
    let written: Vec<char> = name.chars().collect();
    let limit = (written.len() / 3).clamp(1, MAX_EDITS);
    let longest = written.len().saturating_add(limit);
    let mut best: Option<(usize, &'n str)> = None;
    for candidate in candidates {
        if candidate == name {
            continue;
        }
        let length = candidate.chars().take(longest.saturating_add(1)).count();
        if length.abs_diff(written.len()) > limit {
            continue;
        }
        let chars: Vec<char> = candidate.chars().collect();
        let Some(edits) = distance(&written, &chars, limit) else {
            continue;
        };
        if edits >= written.len() {
            continue;
        }
        if best.is_none_or(|(best_edits, best_name)| (edits, candidate) < (best_edits, best_name)) {
            best = Some((edits, candidate));
        }
    }
    best.map(|(_, candidate)| candidate)
}

/// The optimal string alignment distance between `a` and `b` (the fewest
/// insertions, deletions, replacements and adjacent swaps that turn one into
/// the other, with no substring edited twice) if it is at most `limit`.
///
/// Only the band of the edit-distance table within `limit` of its diagonal
/// is filled, and the computation stops as soon as a whole row exceeds
/// `limit`, since the distance cannot shrink after that.
fn distance(a: &[char], b: &[char], limit: usize) -> Option<usize> {
    // Cells outside the band hold `far`, which is more than `limit`.
    let far = limit.saturating_add(1);
    let width = b.len().saturating_add(1);
    // Rows of the table for the prefixes of `a` of length `i - 1`
    // (`before`), `i` (`previous`) and `i + 1` (`current`).
    let mut before = vec![far; width];
    let mut previous: Vec<usize> = (0..width).map(|j| j.min(far)).collect();
    for (i, &from) in a.iter().enumerate() {
        let row = i.saturating_add(1);
        let mut current = vec![far; width];
        if let Some(first) = current.first_mut() {
            *first = row.min(far);
        }
        let low = row.saturating_sub(limit).max(1);
        let high = row.saturating_add(limit).min(b.len());
        for col in low..=high {
            let j = col - 1;
            let Some(&to) = b.get(j) else {
                break;
            };
            let cost = usize::from(from != to);
            let mut edits = (cell(&previous, col, far) + 1)
                .min(cell(&current, j, far) + 1)
                .min(cell(&previous, j, far) + cost);
            let swapped =
                i > 0 && j > 0 && a.get(i - 1) == Some(&to) && b.get(j - 1) == Some(&from);
            if swapped {
                edits = edits.min(cell(&before, j - 1, far) + 1);
            }
            if let Some(slot) = current.get_mut(col) {
                *slot = edits.min(far);
            }
        }
        if current.iter().all(|&edits| edits > limit) {
            return None;
        }
        before = previous;
        previous = current;
    }
    previous.last().copied().filter(|&edits| edits <= limit)
}

/// The table cell at `index` of `row`, or `far` outside it.
fn cell(row: &[usize], index: usize, far: usize) -> usize {
    row.get(index).copied().unwrap_or(far)
}
