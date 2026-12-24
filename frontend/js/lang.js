// The language of the page. The English text is the key of the table that a page in another
// language loads first, so a missing entry shows up in English instead of breaking.

const { lang } = document.documentElement;
const locale = lang === 'ro' ? 'ro-RO' : 'en-GB';
const rules = new Intl.PluralRules(locale);
const words = {};

export { lang, locale };
/** Where the pages of this language live, and what the server needs to answer in it. */
export const base = lang === 'en' ? '' : `/${lang}`;
export const spoken = lang === 'en' ? {} : { lang };

export function learn(table) { Object.assign(words, table); }

const fill = (text, values) => text.replace(/\{(\d)\}/g, (_, i) => values[i]);
export const tr = (text, ...values) => fill(words[text] ?? text, values);

/** "1 move", "3 moves". A table lists one form for each plural rule of its language. */
export function count(n, word) {
  const forms = words[`#${word}`];
  return forms ? fill(forms[rules.select(n)], [n]) : `${n} ${word}${n === 1 ? '' : 's'}`;
}

export const num = (v, d = 0) => (Number(v.toFixed(d)) || 0)                // no minus in front of zero
  .toLocaleString(locale, { minimumFractionDigits: d, maximumFractionDigits: d }).replace('-', '−');
export const significant = (v, n) => v.toLocaleString(locale, { maximumSignificantDigits: n });
export const list = (items) => new Intl.ListFormat(locale).format(items);
export const date = (day, options) => new Date(`${day}T12:00:00Z`).toLocaleDateString(locale, options);

const COMPASS = 'N NNE NE ENE E ESE SE SSE S SSW SW WSW W WNW NW NNW'.split(' ');
const west = (s) => (lang === 'ro' ? s.replaceAll('W', 'V') : s);
export const compass = (degrees) => west(COMPASS[Math.round(degrees / 22.5) % 16]);
export const northSouth = (lat) => (lat >= 0 ? 'N' : 'S');
export const eastWest = (lon) => (lon >= 0 ? 'E' : west('W'));
