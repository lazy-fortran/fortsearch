# fortsearch

Full-text search in Fortran: analysis of words, index files that never change, and ranking. In the making for [slopsearch](https://github.com/lazy-fortran/.github/blob/main/ARCHITECTURE.md#first-service), the first service of the stack.

## Words

Pages and questions go through the same analysis:

| Text | Terms |
|---|---|
| `Straße`, `STRASSE` | one spelling by Unicode folding, without marks on letters |
| `Müller`, `Mueller` | one term on German pages |
| `melting`, `melts` | `melt`. English and German have a stemmer, chosen by the language of the page |
| `Dampfschifffahrt` | the word and its parts `dampf`, `schiff`, `fahrt` |
| `parseHtmlPage`, `file_read_at` | the name and its parts |
| `1.000`, `3.14`, `30.12.2026`, `C++`, `C#` | a term each, and the parts of dates |
| Chinese, Japanese, Korean, Thai | pairs of characters |

`next_word` finds the words of a text and `terms_of_word` gives their terms.

The stemmers follow the algorithms of [Snowball](https://snowballstem.org) (BSD licence, Martin Porter and Richard Boulton). All 42650 words of its English vocabulary agree, and all but four of the 35053 German ones, which have the letters é or ç.
