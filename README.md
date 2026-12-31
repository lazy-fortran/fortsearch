# fortsearch

Full-text search in Fortran: analysis of words, index files that never change, and ranking by BM25F. Most of an index file can lie on a distant store: a search knows from a small local part which ranges it needs and asks for them in two or three rounds. It is the search engine of [slopsearch](https://github.com/lazy-fortran/.github/blob/main/ARCHITECTURE.md#first-service).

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

- A file of an older version of the format is refused with a message and has to be built again.
- `builder_bytes` tells the memory in use, so that a batch ends at a limit of the caller.
- With `keep_texts=.false.` a file has no titles and texts, for a caller who has them in a store of his own. A hit then has its address, identity, language and time, and `hit_show(hit, question, answer%weight, title, text, finder)` adds title and passage with their marks. The `type(finder_t), allocatable :: finder` is the same for all hits of a question. The hits and scores are the same, except that some hits of a question with a phrase do not have it: all its words are there, and the filter lets about one pair of words in four pass that is not side by side. `hit_show` tells in `hit%has_phrases`, so ask for more hits than are needed. The optional argument `gain` returns what closeness adds to the score (Ranking), from which the caller makes a better order.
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

One call is one round, so all its ranges should be asked for at once. Round one reads the blocks with the best pages of each word, about `eager_bytes` (256 MB unless given). Round two reads the texts of the hits and the blocks that can still matter, and a third round is needed if these change the hits. For a phrase a round reads the filters of the best 256 pages with all its words, about 184 bytes each, and further rounds the texts of those that may have it, 30 for 10 hits, then more, until enough have the phrase. After the filters of 16384 pages or 500 texts the search ends with `answer%is_complete = .false.`. The hits and scores do not depend on what is local. Memory for `most_bytes` (2 GB unless given) is the limit of a question, which gets the status `STD_ERR_BUSY` beyond it.

### Files in a bucket

`cached_reader_t` is a reader for index files that lie far away, with a limited part of them in a file on a local disk:

```fortran
type(cache_t), target :: cache                              ! one for all threads
type(cached_reader_t) :: reader                             ! one for each
call cache_open(cache, 'folder/blocks', most_bytes, status)
call cache_add(cache, 'a', file_bytes)                      ! each index file
reader%cache => cache
reader%distant => bucket                                    ! an own block_reader_t
call index_open(index, reader, 'a', file_bytes, status)
call hot_ranges(index, ranges)
call cache_pin(reader, ranges(k), status)                   ! the first ones, as many as there is room for
call search([index], question, reader, answer, status)
call cache_close(cache, status)
```

- `distant%read` is called once for a round that misses something, with all ranges that are missing, in whole blocks of 4096 bytes. It should ask for them at the same time.
- `hot_ranges` names the local part and, in a file without texts, the addresses of the pages. They take 53 of 708 bytes per page and spare each answer a round. The third range has the filters for phrases, 185 bytes per page. With it a phrase only reads its lists of pages from afar.
- A block goes when it was not used since the last pass over all blocks. Pinned ones stay. They can take up to three quarters of the cache.
- `cache_close` keeps what is there for the next `cache_open` with the same size. After a crash the cache starts empty.
- A name always means the same bytes. `cache_remove` forgets it. A cache is for one program at a time.
- Merging and walking read whole files and take the distant reader itself.

One file with 10 062 800 pages, which are 25 copies of the pages below, 648 bytes per page without texts. Each round of the distant reader is made to take 34 ms, whatever it reads. The cache had seen 20 000 other questions made of titles of pages.

| median / 90 %, ms | 25 % on the disk | 50 % | distant ranges and MB of a question, 25 % |
|---|---:|---:|---:|
| 1000 questions made of titles, 1 to 5 words | 38 / 45 | 8 / 39 | 4, 0.4 |
| one word | 35 / 39 | 2 / 35 | 1, 0.1 |
| two words | 40 / 43 | 5 / 38 | 3, 0.5 |
| three words | 42 / 48 | 38 / 42 | 5, 0.7 |
| two of the most frequent words | 11 / 49 | 6 / 14 | 3, 0.5 |
| `+a +b` | 41 / 45 | 8 / 41 | 3, 0.5 |
| five words of a sentence | 49 / 60 | 42 / 49 | 8, 1.2 |
| phrase of two words | 81 / 90 | 73 / 83 | 245, 1.8 |
| phrase of three words | 82 / 93 | 76 / 85 | 264, 1.8 |

A phrase reads the filters of 256 pages from as many places.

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
| `[words](address)` | the words, not the address of the link |

`next_word` finds the words of a text and `terms_of_word` gives their terms.

The stemmers follow the algorithms of [Snowball](https://snowballstem.org) (BSD licence, Martin Porter and Richard Boulton). All 42650 words of its English vocabulary agree, and all but four of the 35053 German ones, which have the letters é or ç. German stems in -as, -os and -ys lose the s afterwards, except those in -los, so that Autos and Auto are one term.

## Ranking

The score of a page is a sum over the words $t$ of the question,

$$\sum_t \ln\left(1 + \frac{N - n_t + 1/2}{n_t + 1/2}\right) \frac{w_t}{k_1 + w_t}, \qquad w_t = \sum_f \frac{g_f\, h_{tf}}{1 - b_f + b_f\, l_f / u_f},$$

with $N$ pages, $n_t$ of them with the word, $h_{tf}$ its frequency in field $f$, $l_f$ the length of the field in words and $k_1 = 2$.

| Field | $g_f$ | $b_f$ | $u_f$ |
|---|---:|---:|---:|
| title | 5 | 0.5 | 8 |
| headings | 3 | 0.5 | 20 |
| text | 1 | 0.75 | 600 |
| address | 2 | 0.5 | 8 |

The fraction is rounded to one of 31 levels, each 12 % above the one below, from 0.03 to 1. All parts of a compound or a name together count 0.6 of the word. The usual lengths $u_f$ are constants, so that the fraction of a page never changes when files are merged.

The pages of a frequent word are kept in layers by falling fraction ([Ding, Suel 2011](https://research.engineering.nyu.edu/~suel/papers/bmw.pdf), section 7.1), so that few blocks have the best ones.

### Closeness

The lists do not have the places of words, but `hit_show` has the text. Its `gain` is

$$0.6 \sum_{i=1}^{m-1} \min(I_i, I_{i+1}) \frac{a_i}{a_i + 3/2} + 0.3\, \frac{h}{l} \sum_{i \in T} I_i + 0.2 \sum_{i \in W} I_i, \qquad a_i = \sum_{d \le 8} \frac{1}{d^2},$$

with the logarithm $I_i$ of the word $i$ above, of $m$ words without the excluded ones. $a_i$ is a sum over the pairs of an occurrence of word $i$ and one of word $i + 1$, in either order and $d$ words apart, in the title and in the first 40 000 bytes of the text. $T$ are the words of the question in the title, which has $l$ words, $h$ of them from the question. $W$ are the words that stand in one of them as they are written in the question, since a stem may join words that have nothing in common, such as `stellarator` and `stellar`.

The sum of $1/d^2$ in the form of BM25 is from [Büttcher, Clarke, Lushman 2006](https://plg.uwaterloo.ca/~claclark/sigir2006_term_proximity.pdf). There each word has a sum over its neighbours of any kind among the words of the question, and its weight is at most 1. Here only words count that follow each other in the question. The other two terms are ours.

The weight of $W$ was measured with 7983 pages of a search service, 220 questions of three words from titles of known pages, and 51 questions with words whose stems are shared:

| Weight | mean reciprocal rank of the known page | hits of the first ten that have the word as it is written |
|---|---:|---:|
| 0 | 0.658 | 8.0 |
| 0.1 | 0.661 | 8.8 |
| 0.2 | 0.658 | 9.1 |
| 0.4 | 0.658 | 9.3 |

A caller sorts the first hits by score and gain, 30 of them in the measurements below.

## Measurements

402 512 pages of the web with 6.1 kB of text (median 2.1 kB), most of them English and German. One core of an Apple M3 Ultra, compared with version 1 of the format and with [Tantivy](https://github.com/quickwit-oss/tantivy) 0.25 with its usual tokenizer, stored fields and one segment.

| Bytes per page | version 1 | now | Tantivy |
|---|---:|---:|---:|
| local part | 29 | 17 | |
| lists of pages | 846 | 471 | 565 |
| positions | 1098 | 0 | 1312 |
| pairs of neighbouring words | 0 | 185 | |
| names of words | in the lists | 0 | 202 |
| addresses, without texts | | 36 | |
| all without texts | 1973 | 708 | 2079 |
| texts | 2064 | 2064 | 2900 |

The filters for pairs have 1.5 times as many bytes since this table was made. With 1 000 000 other pages, 312 instead of 208 bytes for each, they let fewer pages through that have the words of a phrase but not the phrase:

| Phrases on at most 400 pages with their words | before | now |
|---|---:|---:|
| 132 of two words | 45 % | 25 % |
| 430 of three words | 33 % | 14 % |

A part of this comes from the language of a page: only the stems of its own language and plain words are looked for. This also helps with older files.

The caller's `identity` comes on top, since hashes cannot be compressed. Building without texts takes 86 s.

| 100 questions, best of 5, 10 hits | version 1 with passages | now with passages | now, pages only | Tantivy, pages only | read, mean |
|---|---:|---:|---:|---:|---:|
| median / 90 %, ms | | | | | MB |
| one word | 0.57 / 0.91 | 0.53 / 0.69 | 0.04 / 0.14 | 0.08 / 0.25 | 0.11 |
| rare word | 0.58 / 0.75 | 0.49 / 0.65 | 0.02 / 0.04 | 0.01 / 0.01 | 0.10 |
| two words | 1.2 / 1.8 | 0.87 / 1.3 | 0.21 / 0.39 | 0.14 / 0.26 | 0.15 |
| three words | 1.6 / 2.6 | 1.2 / 1.7 | 0.28 / 0.60 | 0.21 / 0.40 | 0.19 |
| two of the most frequent words | 2.1 / 3.1 | 1.0 / 1.6 | 0.43 / 0.87 | 0.95 / 1.6 | 0.32 |
| `+a +b` | 1.2 / 1.7 | 0.97 / 1.5 | 0.27 / 0.48 | 0.12 / 0.38 | 0.16 |
| five words of a sentence | 2.7 / 4.3 | 2.0 / 3.3 | 0.57 / 1.1 | 1.7 / 2.6 | 0.49 |
| phrase of two words | 2.5 / 4.8 | 11 / 57 | 0.88 / 2.3 | 0.33 / 4.7 | 2.1 |
| phrase of three words | 4.9 / 14 | 29 / 119 | 2.0 / 6.2 | 0.21 / 3.7 | 4.2 |
| the same with 8 threads | | 20 / 39 | 1.7 / 3.7 | | 4.2 |
| the same without texts in the file | | 2.5 / 3.1 | 1.0 / 1.6 | | 0.55 |

All questions without a phrase took two rounds, phrases 3 without texts in the file and up to 11 with them.

Larger files are copies of these pages merged into one, so they have the same words and many equal pages. The mean of what a question reads, without texts in the file, and the time with 8 threads:

| 10 hits | 1.2 million pages, MB | 10 million, MB | 101 million, MB | rounds | ms, median / 90 % |
|---|---:|---:|---:|---:|---:|
| 1000 questions made of titles, 1 to 5 words | 0.44 | 3.0 | 30 | 2 | 11 / 38 |
| one word | 0.13 | 0.46 | 3.9 | 2 | 3.4 / 12 |
| two words | 0.26 | 1.5 | 14 | 2 | 10 / 22 |
| three words | 0.37 | 2.5 | 24 | 2 | 14 / 36 |
| two of the most frequent words | 0.78 | 5.9 | 59 | 2 | 30 / 57 |
| `+a +b` | 0.26 | 1.5 | 14 | 2 | 11 / 24 |
| five words of a sentence | 1.3 | 10 | 102 | 2 | 50 / 88 |
| phrase of two words | 0.77 | 4.1 | 38 | 3.3 | 28 / 48 |
| phrase of three words | 1.1 | 6.7 | 64 | 3.7 | 50 / 99 |

Rounds and times are those of 101 million pages. Such a file has 643 bytes per page, 12 of them in the local part.

`fortsearch build`, `merge`, `sizes`, `ask` and `measure` are the program for this. `test/exhaustive.py` computes scores of all pages by the formula above, without code from here, and compares them with the output of `measure`.

## Quality

nDCG@10 for questions with rated pages, each set of pages in an index of its own. Tantivy without weights for fields, which gives it higher values here, and with its stemmer for the language.

| Questions | pages | fortsearch | with closeness | Tantivy | with stemmer |
|---|---:|---:|---:|---:|---:|
| 300 [SciFact](https://huggingface.co/datasets/BeIR/scifact), English | 5 183 | 0.689 | 0.688 | 0.624 | 0.661 |
| 799 [MIRACL](https://huggingface.co/datasets/mteb/MIRACLRetrievalHardNegatives), English | 178 768 | 0.334 | 0.366 | 0.319 | 0.329 |
| 305 MIRACL, German | 71 277 | 0.204 | 0.252 | 0.183 | 0.210 |
| 1500 [GermanQuAD](https://huggingface.co/datasets/mteb/germanquad-retrieval) | 474 | 0.955 | 0.955 | 0.883 | 0.920 |
| 1500 [GerDaLIR](https://huggingface.co/datasets/mteb/GerDaLIRSmall), German case law | 9 969 | 0.480 | 0.494 | 0.587 | 0.586 |
| 2400 texts of links to one of the pages of the web above, at most a quarter of them the begin of its title | 402 512 | 0.616 | 0.661 | | |

[Thakur and others (2021)](https://arxiv.org/abs/2104.08663) give 0.665 for BM25 on SciFact. $k_1$ was chosen with these questions among 1.2, 2, 2.5 and 3, so the values are not those of an independent test. Nor are those with closeness, whose constants were chosen with all sets but GerDaLIR. With the first 20 hits instead of 30 in a new order, MIRACL gives 0.361 and 0.247 and the links 0.657, with 100 hits 0.373, 0.253 and 0.663. With 5000, 10 000 and 20 000 bytes of text instead of 40 000, GerDaLIR gives 0.480, 0.479 and 0.490, with all bytes 0.495, and the other sets differ by at most 0.001. The questions of GerDaLIR have 93 words on average, of which a question here keeps the first 40. With questions of 40 words the values are 0.451, 0.475 and 0.469.

## Limits

- Phrases of frequent words that are seldom side by side take long, since the filter lets false pages pass and their texts have to be read. After 500 texts the search gives what it has found.
- From ten million pages on the bytes that a question reads grow about as fast as the number of pages.
- A page with 10 kB of text takes about 1.2 kB, of which the filter is 340 bytes.
- A word is known by 48 bits of a hash. In a file with ten million words a question for a word that no page has finds another one once in 28 million times.
- A question has at most 40 words. `question%is_cut` tells if there were more.
- A file has at most $2^{31} - 2$ pages.
- Words of other languages than English and German have no stems.
