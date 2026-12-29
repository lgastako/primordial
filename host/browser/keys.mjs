// The names of keys pressed in a browser, the same as a terminal gives them
// (tui/keys.mjs).

import { plainKey } from '../tui/keys.mjs';

const NAMED = {
  Enter: 'Enter', Backspace: 'Backspace', Tab: 'Tab', Escape: 'Escape',
  ArrowUp: 'Up', ArrowDown: 'Down', ArrowLeft: 'Left', ArrowRight: 'Right',
  Home: 'Home', End: 'End', PageUp: 'PageUp', PageDown: 'PageDown',
  Insert: 'Insert', Delete: 'Delete',
};

// The name for a keydown event, or null if it is left to the browser. That is
// so for ordinary text, which arrives as input (from an input method,
// perhaps), and for the browser's own shortcuts, such as those for the clipboard.
export function keyName(event, mac) {
  const { key, code, ctrlKey, altKey, shiftKey, metaKey } = event;
  if (event.isComposing || metaKey) return null;
  if (Object.hasOwn(NAMED, key)) {
    // Shift-Tab is the way out for people who use only the keyboard.
    return shiftKey && (key === 'Tab' || key === 'Insert') ? null : NAMED[key];
  }
  // AltGr counts as Ctrl and Alt on some systems, but it is for typing text.
  if (event.getModifierState?.('AltGraph')) return null;
  if (ctrlKey && !altKey && !shiftKey) {
    // On a keyboard for another alphabet, the letter that is in that place.
    const letter = /^[a-z]$/i.test(key) ? key : /^Key([A-Z])$/.exec(code ?? '')?.[1];
    if (!letter || (!mac && letter.toLowerCase() === 'v')) return null;
    return plainKey(String.fromCharCode(letter.charCodeAt(0) & 31));
  }
  // Option is for typing text on a Mac.
  if (altKey && !ctrlKey && !mac && Array.from(key).length === 1) return `Alt-${key}`;
  return null;
}
