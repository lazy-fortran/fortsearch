# Index file, version 1

An index file holds a batch of pages and never changes. It has two parts:

| Part | Contents | Read |
|---|---|---|
| blocks | texts of the pages, lists of pages for each term, positions | in ranges, on demand |
| local part | everything that tells which ranges a search needs | once, as a whole |

Pages are numbered from 0 in the order in which they were added. Terms are sorted by their bytes.

## Numbers

| Name | Bytes |
|---|---|
| byte | one, 0 to 255 |
| number | 7 bits per byte, lowest first, the top bit set in all but the last byte |
| long | 8 bytes, lowest first |

**Packed numbers**: 1 to 128 numbers, whose count the reader knows. A byte with the width $w$, a byte with the count of large ones, the low $w$ bits of all numbers, and for each large one a byte with its index and a number with its bits above $w$. The low bits lie in four columns of 32-bit words, lowest byte first: word $j$ of column $c$ is word $4j + c$, and number $k$ takes the bits from $w \lfloor k/4 \rfloor$ on of column $k \bmod 4$. There are $4 \lceil w \lceil n/4 \rceil / 32 \rceil$ words for $n$ numbers.

**Column**: one number for each of $n$ things. A long with $n$, a long for each group of 128 with its place behind these places, then the groups: the smallest number, the largest minus the smallest, and if this is not 0 the differences to the smallest as packed numbers.

**Dictionary**: sorted texts of up to 255 bytes with rising numbers. A long with the count, a long with the number of groups, a long that is not below any of the numbers, a long for each group of 16 with its place behind these places, then the groups. The first entry of a group is a byte with the length, the text and its number. Each other entry is a byte with the count of bytes shared with the text before, a byte with the count of the others, these bytes, and the difference to the number before.

## Blocks

The texts come first, then the terms by rising name. Rare terms and common ones alternate as the names demand.

**Frame of texts**: a Zstandard frame. It holds whole records of consecutive pages and is closed at 16 KiB. Each record begins with its length as a number, then

| Field | Type |
|---|---|
| seconds since 1970, language (see below) | two numbers |
| address, title, identity, text | each a number with the length, then the bytes. Title and text are empty if the caller keeps them |

**Block of rare terms**: terms on fewer than 128 pages. It is closed at 4 KiB. For each term: a byte with the count of bytes shared with the term before in the block, a byte with the count of the others, these bytes, the count of pages, the length of the record, the record. A record has for each page

1. the distance to the page before minus 1 (to −1 for the first page)
2. $t + 16 h_1 + 256 h_2 + 4096 h_4$ with the levels $h_f$ of the frequencies in title, headings and address, and $t$ that of the text with 0 and 1 exchanged
3. only if a level is above 7: how many positions there are beyond the sum of the levels' frequencies
4. for each position the distance to the one before minus 1 (to −1 for the first)

**List of a common term**: blocks of 128 pages, the last one with what is left, then a block of positions for each of them.

A block of pages is a byte whose bits 0 to 3 tell the fields in which the term occurs (title, headings, text, address), the distances to the page before minus 1 as packed numbers, and for each such field the levels as packed numbers, those of the text with 0 and 1 exchanged.

A block of positions has a number for each page with a level above 7, as in point 3 above, then the distances of all positions as in point 4, in packed groups of 128.

Positions count the words of a page from title over headings and text to address, with a gap between fields. At most 400 positions are kept for a term and a page.

## Levels

Frequencies are rounded down to 0 to 8, 10, 13, 17, 23, 32, 48, 80. Lengths are rounded down to one of 256 values $l_0 = 0$, $l_{k+1} = l_k + \max(1, \lfloor l_k / 15 \rfloor)$.

## Local part

| Section | Contents |
|---|---|
| 1 field lengths | a byte with the level for each page: first the titles of all pages, then headings, text, address |
| 2 time | column over pages, minutes since 1970 |
| 3 language | column over pages: 0 for unknown, otherwise $26a + b + 1$ for the two letters of ISO 639 with a = 0 |
| 4 site | column over pages, index into section 5 |
| 5 names of sites | dictionary. The parts of the host name backwards with the byte 1 between, without `www.`, so that a domain and all names in it are neighbours |
| 6 first page of frame | column over the frames of texts, and at the end the number of pages |
| 7 place of frame | the same with the place in the file, and at the end the place behind the last frame |
| 8 common terms | dictionary. The number is the place of the table in section 9 |
| 9 tables | see below |
| 10 rare terms | dictionary with the first term of each block of rare terms. The number is $2^{23}$ times the place of the block plus its length |

**Table of a common term**: the count of pages, the place of the first block in the file and the length of all blocks of pages, after which the positions follow. Then in groups of 128 blocks four sets of packed numbers: last page minus last page of the block before minus the count of pages in the block, length of the block, length of its positions, and $255 - m$. The score of a term on any page of the block is at most $m/255$ times its inverse document frequency.

**Footer**, 112 bytes: longs with the number of pages, the length of the blocks, which is also where the local part begins, the places of the ten sections and of the footer within the local part, then the eight characters `fsearch1`.
