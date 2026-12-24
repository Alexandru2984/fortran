import { tr } from './lang.js';

/** Hand a text to the phone's share sheet or to the clipboard. */
export async function send(text, notice) {
  if (navigator.share && matchMedia('(pointer: coarse)').matches) {
    await navigator.share({ text }).catch(() => {});
    return;
  }
  try {
    await navigator.clipboard.writeText(text);
    notice(tr('Copied.'));
  } catch { notice(text); }
}
