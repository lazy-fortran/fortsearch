#!/usr/bin/env python3
"""Compares the answers of `fortsearch measure` with scores that this program computes by itself for every page,
from the formula in README.md. Texts have English words of the letters a to z and words with digits only.

    exhaustive.py PAGES ANSWERS HITS
"""
import collections
import math
import re
import sys

try:
    import snowballstemmer
    STEMMER = snowballstemmer.stemmer("english")
except ImportError:
    STEMMER = None

K1 = 1.2
WEIGHT = [5.0, 3.0, 1.0, 2.0]
SHARE = [0.5, 0.5, 0.75, 0.5]
USUAL = [8.0, 20.0, 600.0, 8.0]
FREQUENCIES = [0, 1, 2, 3, 4, 5, 6, 7, 8, 10, 13, 17, 23, 32, 48, 80]
LENGTHS = [0]
while len(LENGTHS) < 256:
    LENGTHS.append(LENGTHS[-1] + max(1, LENGTHS[-1] // 15))
WORD = re.compile(r"[a-z0-9]+")
stems = {}


def down(levels, value):
    return max(x for x in levels if x <= value)


def stem(word, is_english):
    if not is_english or not word.isalpha():
        return word
    if word not in stems:
        stems[word] = STEMMER.stemWord(word)
    return stems[word]


def site_of(address):
    host = re.sub(r"^www\.", "", re.sub(r"[:/].*", "", address.split("://", 1)[-1]))
    return host


class Page:
    def __init__(self, line):
        address, title, headings, self.language, time, text = line.rstrip("\n").split("\t")
        self.address, self.time, self.site = address, int(time), site_of(address)
        self.positions = collections.defaultdict(list)
        self.frequency = collections.defaultdict(lambda: [0, 0, 0, 0])
        place, self.gain = 0, []
        for f, field in enumerate([title, headings, text, address]):
            words = WORD.findall(field.lower())
            for w in words:
                term = stem(w, self.language == "en" and f < 3)
                self.frequency[term][f] += 1
                self.positions[term].append(place)
                place += 1
            place += 1000
            length = down(LENGTHS, len(words))
            self.gain.append(WEIGHT[f] / (1 - SHARE[f] + SHARE[f] * length / USUAL[f]))

    def impact(self, term):
        if term not in self.frequency:
            return 0.0
        w = sum(down(FREQUENCIES, n) * g for n, g in zip(self.frequency[term], self.gain))
        return w / (K1 + w)

    def has_phrase(self, terms):
        return any(all(p + k in self.positions.get(t, []) for k, t in enumerate(terms)) for p in self.positions.get(terms[0], []))


def parse(question):
    """Optional and required words, excluded words, phrases, and the filter."""
    is_english = "lang:en" in question
    optional, required, excluded, phrases, without, tests = [], [], [], [], [], []
    for sign, phrase, piece in re.findall(r'([+-]?)(?:"([^"]*)"|(\S+))', question):
        if phrase:
            words = [stem(w, is_english) for w in WORD.findall(phrase.lower())]
            (without if sign == "-" else phrases).append(words)
        elif piece.startswith("site:"):
            tests.append(lambda p, s=piece[5:]: p.site == s or p.site.endswith("." + s))
        elif piece.startswith("lang:"):
            tests.append(lambda p, s=piece[5:]: p.language == s)
        elif piece.startswith("after:"):
            tests.append(lambda p, s=int(piece[6:]): p.time // 60 * 60 >= (s - 1970) * 31556952 // 86400 * 86400)
        else:
            words = [stem(w, is_english) for w in WORD.findall(piece.lower())]
            {"": optional, "+": required, "-": excluded}[sign].extend(words)
    return optional, required, excluded, phrases, without, tests


def answer(pages, containing, question, hits):
    optional, required, excluded, phrases, without, tests = parse(question)
    must = list(dict.fromkeys(required)) + [w for p in phrases for w in p]
    scored = list(dict.fromkeys(optional)) + must
    idf = {t: math.log(1 + (len(pages) - len(containing[t]) + 0.5) / (len(containing[t]) + 0.5)) for t in scored}
    candidates = set.intersection(*(containing[t] for t in must)) if must else set.union(*(containing[t] for t in scored))
    result = []
    for n in candidates:
        p = pages[n]
        if any(t in p.frequency for t in excluded) or not all(test(p) for test in tests):
            continue
        if not all(p.has_phrase(x) for x in phrases) or any(p.has_phrase(x) for x in without):
            continue
        result.append((-sum(idf[t] * p.impact(t) for t in scored), n))
    result.sort()
    return result


def main():
    pages = [Page(line) for name in sys.argv[1].split(",") for line in open(name)]
    number = {p.address: n for n, p in enumerate(pages)}
    containing = collections.defaultdict(set)
    for n, p in enumerate(pages):
        for t in p.frequency:
            containing[t].add(n)
    hits, faults, questions = int(sys.argv[3]), 0, 0
    for line in open(sys.argv[2]):
        parts = line.rstrip("\n").split("\t")
        questions += 1
        right = answer(pages, containing, parts[0], hits)
        exact = {n: -s for s, n in right}
        found = [(number[h.rsplit("=", 1)[0]], float(h.rsplit("=", 1)[1])) for h in parts[6:]]
        ok = len(found) == min(hits, len(right)) and len({n for n, _ in found}) == len(found)
        ok = ok and all(n in exact and abs(exact[n] - s) < 1e-4 for n, s in found)
        ok = ok and all(abs(s + r[0]) < 1e-4 for (_, s), r in zip(found, right))
        if not ok:
            faults += 1
            if faults <= 5:
                print("wrong:", parts[0], "\n  found", found[:5], len(found), "\n  right", [(n, -s) for s, n in right[:5]], len(right))
    print(f"{questions} questions, {faults} wrong, {len(pages)} pages")
    sys.exit(faults > 0)


if __name__ == "__main__":
    main()
