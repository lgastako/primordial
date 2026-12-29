// How many columns text takes in a terminal.
//
// Terminals disagree about some characters, and no table fits them all. So the
// widths here are rather too large than too small, and whoever draws has to put
// what follows a character that isn't ASCII in its column explicitly. Then a
// disagreement leaves a gap, and never moves or hides the rest of the row.

// Characters that join the one before: accents and the like, variation selectors, joiners.
const JOINS = '[\\p{Mn}\\p{Me}\\p{Default_Ignorable_Code_Point}]';
const CLUSTER = new RegExp(`${JOINS}+|[^]${JOINS}*`, 'gu');
const ONLY_JOINS = new RegExp(`^${JOINS}`, 'u');

// The blocks with East Asian Wide and Fullwidth characters, as a whole, and emoji.
const WIDE = new RegExp('^(?:[' + [
  '\\u1100-\\u115f', '\\u2329\\u232a', '\\u2630-\\u2637', '\\u268a-\\u268f', '\\u2e80-\\u303e',
  '\\u3041-\\ua4cf', '\\ua960-\\ua97f', '\\uac00-\\ud7a3', '\\uf900-\\ufaff', '\\ufe10-\\ufe19',
  '\\ufe30-\\ufe6f', '\\uff01-\\uff60', '\\uffe0-\\uffe6', '\\u{16fe0}-\\u{18dff}',
  '\\u{1aff0}-\\u{1b2ff}', '\\u{1d300}-\\u{1d37f}', '\\u{1f200}-\\u{1f2ff}', '\\u{20000}-\\u{3fffd}',
  '\\p{Emoji_Presentation}',
].join('') + ']|\\p{Emoji}\\ufe0f)', 'u');

// Split text into the pieces that are drawn as one, each with its width in columns.
export function clusters(text) {
  return (text.match(CLUSTER) ?? []).map((piece) => ({ text: piece, width: clusterWidth(piece) }));
}

function clusterWidth(piece) {
  if (/^[ -~]$/.test(piece)) return 1;
  // Without anything to join, it gets a column of its own.
  if (ONLY_JOINS.test(piece)) return 1;
  return WIDE.test(piece) ? 2 : 1;
}

export function columns(text) {
  return clusters(text).reduce((sum, c) => sum + c.width, 0);
}
