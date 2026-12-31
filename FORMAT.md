# Index file, version 4

An index file holds a batch of pages and never changes. It has two parts:

| Part | Contents | Read |
|---|---|---|
| blocks | texts of the pages, pairs of neighbouring words, lists of pages for each term | in ranges, on demand |
| local part | everything that tells which ranges a search needs | once, as a whole |

Pages are numbered from 0 in the order in which they were added. A term is known by its **key** of 6 bytes, highest first, and terms are sorted by it.

## Numbers

| Name | Bytes |
|---|---|
| byte | one, 0 to 255 |
| number | 7 bits per byte, lowest first, the top bit set in all but the last byte |
| long | 8 bytes, lowest first |

**Packed numbers**: 1 to 128 numbers, whose count the reader knows. A byte with the width $w$, a byte with the count of large ones, the low $w$ bits of all numbers, and for each large one a byte with its index and a number with its bits above $w$. The low bits lie in four columns of 32-bit words, lowest byte first: word $j$ of column $c$ is word $4j + c$, and number $k$ takes the bits from $w \lfloor k/4 \rfloor$ on of column $k \bmod 4$. There are $4 \lceil w \lceil n/4 \rceil / 32 \rceil$ words for $n$ numbers.

**Column**: one number for each of $n$ things. A long with $n$, a long for each group of 128 with its place behind these places, then the groups: the smallest number, the largest minus the smallest, and if this is not 0 the differences to the smallest as packed numbers.

**Key**: the bytes of the term go into $h$, which starts as their count, 4 at a time as a number with the lowest byte first, then the up to 3 last ones one by one: $h \leftarrow m(h \oplus x)$ with $m(h) = y \oplus \lfloor y / 2^{29} \rfloor$ and $y = 2097192037\,(h \bmod 2^{32}) + \lfloor h / 2^{32} \rfloor$. The key is $\lfloor h / 2^{48} \rfloor \oplus (h \bmod 2^{48})$.

**Dictionary**: sorted texts of up to 255 bytes with rising numbers. A long with the count, a long with the number of groups, a long that is not below any of the numbers, a long for each group of 16 with its place behind these places, then the groups. The first entry of a group is a byte with the length, the text and its number. Each other entry is a byte with the count of bytes shared with the text before, a byte with the count of the others, these bytes, and the difference to the number before.

## Blocks

The texts come first, then the pairs of all pages, then the terms by rising key. Blocks of short lists and long lists alternate as the keys demand.

**Frame of texts**: a Zstandard frame. It holds whole records of consecutive pages and is closed at 16 KiB or 32 records. A reader takes any number of records. Each record begins with its length as a number, then

| Field | Type |
|---|---|
| seconds since 1970, language (see below) | two numbers |
| address, title, headings, identity, text | each a number with the length, then the bytes. Title, headings and text are empty if the caller keeps them |

**Pairs of a page**: a filter that tells which terms stand side by side. For a pair of terms with the keys $a$, $b$ as numbers let $h = m(m(m(m(a)) \oplus b))$. In a filter with $8n$ bits the pair sets bit $\lfloor (h \bmod 2^{32})\, 8n / 2^{32} \rfloor$ and bit $\lfloor (\lfloor h / 2^{32} \rfloor \bmod 2^{31})\, 8n / 2^{31} \rfloor$, where bit $i$ is bit $i \bmod 8$ of byte $\lfloor i / 8 \rfloor$. The pairs are, within a field, those of a term that the word before ends with and a term that the next word begins with, and those of consecutive parts of one word. A word begins and ends with its terms as a whole, begins with those of its first part and ends with those of its last one. The filter has $n = \lfloor s\, 2^{\lfloor (l - 1) / 4 \rfloor} / 8 \rfloor$ bytes with $s = 16, 19, 23, 27$ for $(l - 1) \bmod 4 = 0, 1, 2, 3$, and none for level $l = 0$. The level is the smallest one with $2n$ not below the number of different pairs, so that a pair that a page does not have is found in it about once in 7 times. A writer may take another one.

**Block of short lists**: terms on fewer than 2048 pages. It is closed with 128 terms or at 4096 pages in all lists together. All its parts are packed numbers:

1. the number $n$ of terms, as one packed number
2. for each term the low 24 bits of the distance from the key before, or from 0
3. for each term the other bits of this distance
4. for each term the count of its pages minus 1
5. for each page of the first term, then of the second and so on, the distance from the page before minus 1 (from −1 for the first of a term), in groups of 128 numbers without regard to the terms
6. for each page in the same order the impact minus 1, in the same groups

**Long list**: terms on 2048 pages and more. The list has up to 6 layers. The first one has the pages with the highest impacts, the next those below, and so on. Each layer has blocks of 128 pages by rising number, the last one with what is left. A block has the distances from the page before in the layer minus 1 as packed numbers, a byte with the largest impact in it, and the differences of all impacts from it as packed numbers.

## Impact

The impact of a term in a page is $w / (k_1 + w)$ with $w$ as in README.md. It is stored as a level $i$ from 1 to 31 that stands for the value $0.03^{(31 - i) / 30}$, the nearest one on a logarithmic scale.

## Local part

| Section | Contents |
|---|---|
| 1 time | column over pages, minutes since 1970 |
| 2 language | column over pages: 0 for unknown, otherwise $26a + b + 1$ for the two letters of ISO 639 with a = 0 |
| 3 site | column over pages, index into section 4 |
| 4 names of sites | dictionary. The parts of the host name backwards with the byte 1 between, without `www.`, so that a domain and all names in it are neighbours |
| 5 first page of frame | column over the frames of texts, and at the end the number of pages |
| 6 place of frame | the same with the place in the file, and at the end the place behind the last frame |
| 7 long lists | dictionary of keys. The number is the place of the table in section 8 |
| 8 tables | see below |
| 9 short lists | dictionary with the first key of each block of short lists. The number is $2^{23}$ times the place of the block plus its length |
| 10 level of pairs | column over pages |
| 11 place of pairs | column over the groups of 128 pages with the place of the first filter in the file, and at the end the place behind the last one. The filters of a group follow each other |

**Table of a long list**: the count of pages and the place of its first block in the file as numbers. 32 bytes $\operatorname{round}(8 \log_2(1 + c_i))$ with the count $c_i$ of pages with impact $i$ from 0 to 31. A byte with the count of layers. For each layer a byte with its smallest impact and the count of its pages as a number. Then for each layer in groups of 128 blocks three sets of packed numbers: last page minus last page of the block before minus the count of pages in the block, length of the block, and 31 minus the largest impact in it. The blocks of all layers follow each other in the file.

**Footer**, 120 bytes: longs with the number of pages, the length of the blocks, which is also where the local part begins, the places of the eleven sections and of the footer within the local part, then the eight characters `fsearch4`.
