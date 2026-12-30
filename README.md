# fortsearch

Full-text search in Fortran: analysis of words, index files that never change, and ranking by BM25F. Most of an index file can lie on a distant store: a search knows from a small local part which ranges it needs and asks for them in at most two rounds. It is the search engine of [slopsearch](https://github.com/lazy-fortran/.github/blob/main/ARCHITECTURE.md#first-service).

```fortran
use fortsearch
type(builder_t) :: builder
type(file_sink_t), target :: sink
call sink%open('a.idx', status)
call builder_open(builder, sink)           ! keep_texts=.false.: see below
call builder_add(builder, page)            ! page_t: address, title, headings, text, identity, language, time
call builder_finish(builder, status)       ! writes the file
call sink%close(status)

type(file_reader_t) :: reader              ! or an own block_reader_t
type(index_t) :: indexes(1)
type(question_t) :: question
type(answer_t) :: answer
call reader%add('a', 'a.idx', status)
call index_open(indexes(1), reader, 'a', reader%size_of('a'), status)
call question_parse('glacier "sea level" -film site:example.org after:2020', question)
call search(indexes, question, reader, answer, status, hits=10)
print *, answer%hits(1)%score, answer%hits(1)%address, answer%hits(1)%passage
```

- `builder_bytes` tells the memory in use, so that a batch ends at a limit of the caller.
- With `keep_texts=.false.` a file has no titles and texts, for a caller who has them in a store of his own. A hit then has its address, identity, language and time, and `hit_show(hit, question, answer%weight, title, text)` adds title and passage with their marks. The hits and scores are the same.
- `merge_indexes(indexes, reader, sink, status)` joins files. Pages marked by `index_remove` are left out. The list of removed pages is kept by the caller.
- `walk_next(walk, index, reader, is_there, status)` gives address and identity of one page after the other, so that a caller without such a list finds the pages to be removed before a merge.
- `index_open_bytes` takes the local part from memory, for example from a mapped file.
- Programs with threads are built with `-frecursive`. One `index_t` serves any number of searches at the same time, each with its own reader.

## Questions

| | |
|---|---|
| `word` | pages with more of these words come first. With `all_words=.true.` every word is required |
| `+word`, `-word` | only pages with it, none with it |
| `"some words"`, `-"some words"` | side by side in one field |
| `site:example.org` | this domain and those in it |
| `lang:de` | language of the page |
| `after:2025`, `before:2026-02-01` | time of the page |

## Store of the caller

An own type extends `block_reader_t` with one procedure:

```fortran
subroutine read(self, ranges, bytes, status)
    ! ranges(k): file, first, length, place. The bytes go to bytes(place + 1:place + length)
```

One call is one round, so all its ranges should be asked for at once. Round one reads lists of words, and positions if there is a phrase. Round two reads the texts of the hits. The hits and scores do not depend on what is local. Memory for `most_bytes` (2 GB unless given) is the limit of a question, which gets the status `STD_ERR_BUSY` beyond it.

`FORMAT.md` describes the file.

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

## Ranking

The score of a page is a sum over the words $t$ of the question,

$$\sum_t \ln\left(1 + \frac{N - n_t + 1/2}{n_t + 1/2}\right) \frac{w_t}{k_1 + w_t}, \qquad w_t = \sum_f \frac{g_f\, h_{tf}}{1 - b_f + b_f\, l_f / u_f},$$

with $N$ pages, $n_t$ of them with the word, $h_{tf}$ its frequency in field $f$, $l_f$ the length of the field in words and $k_1 = 1.2$.

| Field | $g_f$ | $b_f$ | $u_f$ |
|---|---:|---:|---:|
| title | 5 | 0.5 | 8 |
| headings | 3 | 0.5 | 20 |
| text | 1 | 0.75 | 600 |
| address | 2 | 0.5 | 8 |

Frequencies and lengths are rounded down to 16 and 256 levels. All parts of a compound or a name together count 0.6 of the word. The usual lengths $u_f$ are constants, so that the largest value of the fraction in a block of 128 pages stays right when files are merged.

## Measurements

One million generated pages with 5.9 kB of text (median 2.6 kB), 6.7 kB with title, headings and address. A quarter of them is German. They are made of sentences of system documentation with changed and new words. One core of a Ryzen 9 5950X, compared with [Tantivy](https://github.com/quickwit-oss/tantivy) 0.25 with its usual tokenizer, stored fields and one segment.

| Bytes per page | fortsearch | per byte of text |
|---|---:|---:|
| local part | 22.5 | 0.004 |
| lists of common words | 346 | 0.058 |
| rare words | 117 | 0.020 |
| positions of common words | 1463 | 0.246 |
| texts | 1567 | 0.263 |
| all | 3515 | 0.591 |
| Tantivy | 4425 | 0.744 |

Batches of 200 000 pages take 82 s each and 780 MB of memory. Merging five of them takes 87 s and 220 MB.

| 100 questions, best of 5, 10 hits | median | 90 % | read, mean | Tantivy median | 90 % |
|---|---:|---:|---:|---:|---:|
| one word | 1.4 ms | 3.2 ms | 0.16 MB | 0.05 ms | 0.13 ms |
| two words | 2.6 ms | 4.3 ms | 0.30 MB | 0.18 ms | 0.37 ms |
| `+a +b` | 2.6 ms | 4.5 ms | 0.31 MB | 0.69 ms | 1.5 ms |
| two of the most frequent words | 5.3 ms | 8.4 ms | 0.88 MB | 1.4 ms | 2.4 ms |
| five words of a sentence | 4.1 ms | 8.6 ms | 1.5 MB | 2.9 ms | 7.9 ms |
| phrase of three words | 6.6 ms | 27 ms | 9.4 MB | 1.7 ms | 16 ms |

The times of fortsearch contain the passages with marked words, about half of the time for one and two words. Tantivy gives the stored fields only. No question took more than two rounds.

`fortsearch build`, `merge`, `sizes`, `ask` and `measure` are the program for this. `test/exhaustive.py` computes scores of all pages by the formula above, without code from here, and compares them with the output of `measure`.

## Limits

- 400 positions are kept for a word and a page, so a phrase behind the 400th `the` of a page is not found.
- A phrase reads the positions of all blocks that may have its words, in proportion to the number of pages.
- A file has at most $2^{31} - 2$ pages.
- Words of other languages than English and German have no stems.
