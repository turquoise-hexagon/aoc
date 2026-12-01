#!/usr/bin/env python3

from collections import Counter
from functools import reduce
from operator import mul
from sys import stdin

def solve(counts, flag):
    return reduce(mul, map(int, sorted(counts.keys(), key=lambda x: counts[x], reverse=flag)[0:3]))

counts = Counter(stdin)

print(solve(counts, True))
print(solve(counts, False))
