import datetime as dt

import run

DAYS = ["20260101T000000", "20260102T000000", "20260103T000000"]
case = run.Case("floating", dt.datetime(2026, 1, 1), None, "FREQ=DAILY", run.LIMIT)

left_out = run.classify("emacs", case, DAYS[1:], DAYS)
assert left_out and "leaves out DTSTART" in left_out, left_out
for theirs in ([], DAYS[1:2], DAYS):
    why = run.classify("emacs", case, theirs, DAYS[:1])
    assert why is None, (theirs, why)
