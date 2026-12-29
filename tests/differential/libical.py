"""Answers each request line "rule, start, limit, kind" with libical's instances.

A process of its own, since a rule libical rejects can abort it.
"""

import ctypes
import sys

library = ctypes.CDLL(sys.argv[1])
library.icalrecur_expand_recurrence.argtypes = [ctypes.c_char_p, ctypes.c_long, ctypes.c_int,
                                                ctypes.POINTER(ctypes.c_long)]

for line in sys.stdin:
    rule, start, limit, _ = line.rstrip("\n").split("\t")
    found = (ctypes.c_long * int(limit))()
    library.icalrecur_expand_recurrence(rule.encode(), int(start), int(limit), found)
    print(" ".join(str(x) for x in found if x != 0), flush=True)
