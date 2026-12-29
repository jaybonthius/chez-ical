"""Compares the library with other implementations on generated input.

Rules are compared with python-dateutil, libical and Emacs; calendar files
with overrides with recurring-ical-events; parsed and written properties with
python's icalendar. Disagreements are written to <work>/disagreements.txt.
"""

import argparse
import base64
import collections
import datetime as dt
import os
import random
import select
import signal
import subprocess
import sys
import time
from zoneinfo import ZoneInfo

import dateutil.rrule
import icalendar
import recurring_ical_events

HERE = os.path.dirname(os.path.abspath(__file__))
UTC = dt.timezone.utc
FREQUENCIES = ["SECONDLY", "MINUTELY", "HOURLY", "DAILY", "WEEKLY", "MONTHLY", "YEARLY"]
WEEKDAYS = ["MO", "TU", "WE", "TH", "FR", "SA", "SU"]
ZONES = ["Europe/Berlin", "America/New_York"]
LIMIT = 40


class TooSlow(Exception):
    """Raised when an implementation takes longer than it is given."""


def limited(seconds, thunk):
    def stop(*_):
        raise TooSlow()

    signal.signal(signal.SIGALRM, stop)
    signal.setitimer(signal.ITIMER_REAL, seconds)
    try:
        return thunk()
    finally:
        signal.setitimer(signal.ITIMER_REAL, 0)


class Helper:
    """A process that answers one line for each line it is sent."""

    def __init__(self, command):
        self.command = command
        self.process = None

    def ask(self, *fields):
        if self.process is None or self.process.poll() is not None:
            self.process = subprocess.Popen(self.command, stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                                            stderr=subprocess.DEVNULL, text=True, bufsize=1)
        self.process.stdin.write("\t".join(fields) + "\n")
        self.process.stdin.flush()
        if not select.select([self.process.stdout], [], [], 10)[0]:
            self.process.kill()
            self.process.wait()
            self.process = None
            return "error: no answer in 10 s"
        line = self.process.stdout.readline()
        if not line:
            self.process.wait()
            self.process = None
            return "error: the process ended"
        return line.rstrip("\n")

    def close(self):
        if self.process:
            self.process.stdin.close()
            self.process.wait()


def stamp(x):
    if isinstance(x, dt.datetime):
        if x.tzinfo is not None:
            return x.astimezone(UTC).strftime("%Y%m%dT%H%M%SZ")
        return x.strftime("%Y%m%dT%H%M%S")
    return x.strftime("%Y%m%d")


# Rules.

def some(rng, values, most=3):
    # In order: libical gives the instances of an unordered list out of order.
    return ",".join(str(v) for v in sorted(rng.sample(values, rng.randint(1, most))))


def random_rule(rng):
    """A rule that breaks no MUST NOT of RFC 5545 section 3.3.10."""
    freq = rng.choice(FREQUENCIES[:3] if rng.random() < 0.15 else FREQUENCIES[3:])
    parts = [("FREQ", freq)]
    if rng.random() < 0.4:
        parts.append(("INTERVAL", str(rng.choice([2, 3, 4, 5, 7, 10, 13]))))

    def maybe(chance, key, values, most=3):
        if rng.random() < chance:
            parts.append((key, some(rng, values, most)))
            return True
        return False

    weekno = freq == "YEARLY" and maybe(0.2, "BYWEEKNO", [1, 2, 20, 51, 52, 53, -1, -2, -52, -53])
    yearly = freq == "YEARLY"
    maybe(0.3, "BYMONTH", list(range(1, 13)), 4)
    if freq in ("SECONDLY", "MINUTELY", "HOURLY", "YEARLY"):
        maybe(0.15, "BYYEARDAY", [1, 2, 59, 60, 100, 200, 365, 366, -1, -2, -306, -365, -366])
    if freq != "WEEKLY":
        maybe(0.3, "BYMONTHDAY", [1, 2, 13, 15, 28, 29, 30, 31, -1, -2, -3, -28, -29, -30, -31])
    if rng.random() < 0.45:
        days = sorted(rng.sample(WEEKDAYS, rng.randint(1, 3)), key=WEEKDAYS.index)
        if freq in ("MONTHLY", "YEARLY") and not weekno and rng.random() < 0.5:
            most = 5 if freq == "MONTHLY" or any(k == "BYMONTH" for k, _ in parts) else 53
            days = [str(rng.choice([1, 2, 3, 4, most, -1, -2, -most])) + d for d in days]
        parts.append(("BYDAY", ",".join(days)))
    maybe(0.15, "BYHOUR", [0, 1, 2, 3, 9, 14, 23])
    maybe(0.1, "BYMINUTE", [0, 1, 15, 30, 59])
    maybe(0.05, "BYSECOND", [0, 1, 30, 59])
    if any(k.startswith("BY") for k, _ in parts):
        maybe(0.2, "BYSETPOS", [1, 2, 3, 4, -1, -2, -3], 2)
    if rng.random() < (0.6 if freq == "WEEKLY" or weekno else 0.1):
        parts.append(("WKST", rng.choice(WEEKDAYS)))
    return parts


def rule_text(parts):
    return ";".join(f"{k}={v}" for k, v in parts)


class Case:
    def __init__(self, kind, start, zone, rule, limit):
        self.kind, self.start, self.zone, self.rule, self.limit = kind, start, zone, rule, limit

    def dtstart_line(self):
        if self.kind == "date":
            return f"DTSTART;VALUE=DATE:{self.start:%Y%m%d}"
        if self.kind == "zoned":
            return f"DTSTART;TZID={self.zone}:{self.start:%Y%m%dT%H%M%S}"
        return f"DTSTART:{self.start:%Y%m%dT%H%M%S}"


def horizon(freq):
    days = {"SECONDLY": 3, "MINUTELY": 40, "HOURLY": 400, "DAILY": 3000, "WEEKLY": 3000,
            "MONTHLY": 6000, "YEARLY": 20000}[freq]
    return dt.timedelta(days=days)


def dateutil_instances(rule, start, until_date, limit):
    """Dateutil's instances of rule from start, those before until_date."""
    out = []
    for x in dateutil.rrule.rrulestr(rule, dtstart=start, cache=False):
        if x.date() >= until_date or len(out) >= limit:
            break
        out.append(x)
    return out


def make_case(rng):
    """A case whose DTSTART is an instance of its rule, since RFC 5545 leaves
    the set of an unsynchronised DTSTART undefined."""
    kind = rng.choice(["floating", "floating", "date", "zoned"])
    parts = random_rule(rng)
    if kind == "date":
        parts = [(k, v) for k, v in parts if k not in ("BYHOUR", "BYMINUTE", "BYSECOND")]
        if parts[0][1] in ("SECONDLY", "MINUTELY", "HOURLY"):
            parts[0] = ("FREQ", "DAILY")
            parts = [(k, v) for k, v in parts if k != "BYYEARDAY"]
        if len([p for p in parts if p[0].startswith("BY")]) == 1 and parts[-1][0] == "BYSETPOS":
            return None
        if not any(k.startswith("BY") and k != "BYSETPOS" for k, _ in parts):
            parts = [(k, v) for k, v in parts if k != "BYSETPOS"]
    freq = parts[0][1]
    seed = dt.datetime(2021, 1, 1) + dt.timedelta(days=rng.randrange(0, 2500))
    if kind != "date":
        seed += dt.timedelta(hours=rng.choice([0, 1, 2, 3, 9, 23]), minutes=rng.choice([0, 30, 59]),
                             seconds=rng.choice([0, 0, 1]))
    limit_date = (seed + horizon(freq)).date()
    try:
        first = limited(0.3, lambda: dateutil_instances(rule_text(parts), seed, limit_date, 1))
    except (ValueError, IndexError, TooSlow):
        return None
    if not first:
        return None
    start = first[0]
    zone = rng.choice(ZONES) if kind == "zoned" else None
    limit = LIMIT
    end = rng.random()
    if end < 0.3:
        limit = rng.randint(1, 30)
        parts.append(("COUNT", str(limit)))
    elif end < 0.55:
        until = start + dt.timedelta(seconds=rng.randrange(0, int(horizon(freq).total_seconds() / 20)))
        if kind == "date":
            parts.append(("UNTIL", until.strftime("%Y%m%d")))
        elif kind == "zoned":
            aware = until.replace(tzinfo=ZoneInfo(zone)).astimezone(UTC)
            parts.append(("UNTIL", aware.strftime("%Y%m%dT%H%M%SZ")))
        else:
            parts.append(("UNTIL", until.strftime("%Y%m%dT%H%M%S")))
    return Case(kind, start, zone, rule_text(parts), limit)


def window(case):
    freq = case.rule.split(";")[0].split("=")[1]
    return case.start - dt.timedelta(days=2), case.start + horizon(freq)


class Partial(list):
    """The first instances only, the implementation having stopped early."""


class Repeated(list):
    """An answer that holds an instance twice."""


def cut(case, stamps):
    """The stamps before the window's end."""
    end = (window(case)[1] - dt.timedelta(days=2)).strftime("%Y%m%d")
    return [s for s in stamps if s[:8] < end][: case.limit]


def ask_library(library, case):
    low, high = window(case)
    answer = library.ask("rule", case.dtstart_line(), case.rule, low.strftime("%Y%m%d"),
                         high.strftime("%Y%m%d"), str(case.limit))
    if answer.startswith(("error", "unreadable")):
        return answer
    return cut(case, answer.split())


def ask_dateutil(case):
    try:
        rule = case.rule
        start = case.start
        if case.kind == "zoned":
            start = start.replace(tzinfo=ZoneInfo(case.zone))
        elif case.kind == "date" and "UNTIL=" in rule:
            rule = rule + "T235959"
        found = limited(2, lambda: dateutil_instances(rule, start, window(case)[1].date(), case.limit))
    except Exception as e:  # dateutil raises many kinds
        return f"error: {type(e).__name__}: {e}"
    if case.kind == "date":
        return cut(case, [x.strftime("%Y%m%d") for x in found])
    stamps = [stamp(x) for x in found]
    if case.kind == "zoned":
        stamps = sorted(set(stamps))
    return cut(case, stamps)


def ask_libical(libical, case):
    if case.kind == "zoned":
        return None
    rule = case.rule
    if "UNTIL=" in rule:
        rule = rule + ("Z" if case.kind == "floating" else "T000000Z")
    seconds = int(case.start.replace(tzinfo=UTC).timestamp())
    answer = libical.ask(rule, str(seconds), str(case.limit), case.kind)
    if answer.startswith("error"):
        return answer
    out = [dt.datetime.fromtimestamp(int(s), UTC) for s in answer.split()]
    return cut(case, [x.strftime("%Y%m%d" if case.kind == "date" else "%Y%m%dT%H%M%S") for x in out])


def ask_emacs(emacs, case):
    answer = emacs.ask(case.dtstart_line(), case.rule, str(case.limit))
    if answer.startswith("error"):
        return answer
    stamps = answer.split()
    partial = stamps[-1:] == ["partial"]
    if partial:
        stamps = stamps[:-1]
    if len(set(stamps)) < len(stamps):
        return Repeated(cut(case, stamps))
    return Partial(cut(case, stamps)) if partial else cut(case, stamps)


def classify(name, case, theirs, ours):
    """Why an implementation departs from RFC 5545, for the departures found
    by reading each disagreement; None sends a new one to be read."""
    parts = dict(p.split("=") for p in case.rule.split(";"))
    freq = parts["FREQ"]
    negative_monthday = "-" in parts.get("BYMONTHDAY", "")
    if isinstance(theirs, str):
        if "no answer" in theirs:
            return f"{name}: no answer in time"
        return f"{name}: raises"
    if isinstance(ours, str):
        return None
    if name == "dateutil":
        if "BYWEEKNO" in parts and not {"BYDAY", "BYMONTHDAY", "BYYEARDAY"} & set(parts):
            return "dateutil: every day of a week; section 3.3.10 takes the weekday from DTSTART"
        if freq == "WEEKLY" and "BYSETPOS" in parts:
            return "dateutil: starts BYSETPOS's first week at DTSTART, not at the start of the interval"
        if "BYWEEKNO" in parts:
            return "dateutil: counts a week's days by calendar year; ISO 8601 puts a week in its week year"
    elif name == "libical":
        if negative_monthday and freq not in ("MONTHLY",):
            return "libical: loses negative BYMONTHDAY, which section 3.3.10 allows"
        if "-" in parts.get("BYYEARDAY", ""):
            return "libical: loses negative BYYEARDAY, which section 3.3.10 allows"
        if "BYYEARDAY" in parts and "BYMONTH" in parts and not theirs:
            return "libical: nothing for BYYEARDAY limited by BYMONTH"
        limiting = {"HOURLY": {"BYHOUR"}, "MINUTELY": {"BYHOUR", "BYMINUTE"},
                    "SECONDLY": {"BYHOUR", "BYMINUTE", "BYSECOND"}}
        if limiting.get(freq, set()) & set(parts):
            return "libical: a BY part that the table of section 3.3.10 makes a limit expands"
        if "BYSETPOS" in parts:
            return "libical: BYSETPOS not applied to the set of one interval"
        if "BYWEEKNO" in parts:
            return "libical: week numbers other than ISO 8601's from WKST"
        if freq == "YEARLY" and "BYMONTHDAY" in parts and "BYMONTH" not in parts:
            return "libical: BYMONTHDAY in YEARLY not expanded over every month"
        if freq == "WEEKLY" and "WKST" in parts and "INTERVAL" in parts:
            return "libical: weeks of an interval not counted from WKST"
    elif name == "emacs":
        if isinstance(theirs, Repeated):
            return "emacs: an instance twice; section 3.8.5.3 ignores duplicates"
        if "BYWEEKNO" in parts:
            return "emacs: week numbers other than ISO 8601's from WKST"
        if freq == "YEARLY" and "BYMONTHDAY" in parts and "BYMONTH" not in parts:
            return "emacs: BYMONTHDAY in YEARLY not expanded over every month"
        if "-366" in parts.get("BYYEARDAY", ""):
            return "emacs: day -366 of a year of 365 days; section 3.3.10 ignores invalid dates"
        if case.kind == "zoned" and freq in ("HOURLY", "MINUTELY", "SECONDLY"):
            return "emacs: loses instances below DAILY in a zone, which section 3.3.10 limits only by BY parts"
        if freq == "WEEKLY" and "BYMONTH" in parts:
            return "emacs: loses the instance of a week that BYMONTH keeps"
        if "BYSETPOS" in parts and "BYMONTHDAY" in parts:
            return "emacs: BYSETPOS not applied to the whole set of one interval"
    return None


def compare_rules(options, library, report):
    rng = random.Random(options.seed)
    others = {"dateutil": None}
    libical = Helper([options.libical_python, os.path.join(HERE, "libical.py"), options.libical])
    others["libical"] = libical
    emacs = None
    if options.emacs_lisp:
        emacs = Helper(["timeout", "3600", options.emacs, "-Q", "--batch", "-L", options.emacs_lisp,
                        "-l", os.path.join(HERE, "answer.el")])
        others["emacs"] = emacs
    cases = []
    while len(cases) < options.cases:
        case = make_case(rng)
        if case:
            cases.append(case)
    counts = collections.Counter()
    classes = collections.Counter()
    emacs_every = max(1, options.cases // options.emacs_cases) if options.emacs_cases else 0
    for i, case in enumerate(cases):
        ours = ask_library(library, case)
        answers = {"dateutil": ask_dateutil(case), "libical": ask_libical(libical, case)}
        if emacs and emacs_every and i % emacs_every == 0:
            answers["emacs"] = ask_emacs(emacs, case)
        differs = {}
        for name, answer in answers.items():
            if answer is None:
                continue
            if answer == ours or isinstance(answer, Partial) and ours[: len(answer)] == answer:
                counts[name, "agree"] += 1
                continue
            counts[name, "failed" if isinstance(answer, str) or isinstance(ours, str) else "differ"] += 1
            why = classify(name, case, answer, ours)
            classes[why or f"{name}: unexplained"] += 1
            differs[name if why else f"{name} UNEXPLAINED"] = answer
        if differs:
            counts["cases with a disagreement"] += 1
            report.write(f"RULE {case.dtstart_line()} RRULE:{case.rule}\n  ours     {brief(ours)}\n")
            for name, answer in differs.items():
                report.write(f"  {name:8} {brief(answer)}\n")
    libical.close()
    if emacs:
        emacs.close()
    print(f"rules: {len(cases)} cases")
    for name in others:
        if name == "emacs" and not emacs:
            continue
        print(f"  {name}: {counts[name, 'agree']} agree, {counts[name, 'differ']} differ, "
              f"{counts[name, 'failed']} could not answer")
    print(f"  cases with a disagreement: {counts['cases with a disagreement']}")
    for why, n in sorted(classes.items()):
        print(f"    {n:5}  {why}")


def brief(answer):
    if isinstance(answer, str):
        return answer[:200]
    return " ".join(answer[:8]) + (f" … ({len(answer)})" if len(answer) > 8 else "")


# Calendar files with overrides, RDATE and EXDATE.

def vtimezone(zone):
    component = icalendar.Timezone.from_tzid(zone, first_date=dt.date(2020, 1, 1), last_date=dt.date(2032, 1, 1))
    return component.to_ical().decode()


def property_line(name, value, zone, extra=""):
    if not isinstance(value, dt.datetime):
        return f"{name}{extra};VALUE=DATE:{value:%Y%m%d}"
    if zone == "UTC":
        return f"{name}{extra}:{value:%Y%m%dT%H%M%S}Z"
    if zone:
        return f"{name}{extra};TZID={zone}:{value:%Y%m%dT%H%M%S}"
    return f"{name}{extra}:{value:%Y%m%dT%H%M%S}"


def make_file(rng, future_ranges):
    kind = rng.choice(["date", "zoned", "zoned", "utc"])
    zone = {"zoned": rng.choice(ZONES + ["Asia/Kolkata", "Australia/Lord_Howe"]), "utc": "UTC"}.get(kind)
    freq = rng.choice(["DAILY", "WEEKLY", "MONTHLY"])
    step = {"DAILY": 1, "WEEKLY": 7, "MONTHLY": 28}[freq]
    start = dt.datetime(2025, 1, 1) + dt.timedelta(days=rng.randrange(0, 200))
    if freq == "MONTHLY":
        start = start.replace(day=rng.randint(1, 28))
    if kind == "date":
        start = start.date()
        length = dt.timedelta(days=rng.randint(1, 3))
    else:
        start = start.replace(hour=rng.choice([1, 2, 9, 23]), minute=rng.choice([0, 30]))
        length = dt.timedelta(minutes=rng.choice([0, 30, 90, 1500]))
    count = rng.randint(3, 15)
    rule = f"FREQ={freq};COUNT={count}"
    instances = [x if kind != "date" else x.date() for x in
                 dateutil.rrule.rrulestr(rule, dtstart=dt.datetime.combine(start, dt.time())
                                         if kind == "date" else start)]
    lines = ["BEGIN:VEVENT", "UID:series@example.com", "DTSTAMP:20250101T000000Z", "SUMMARY:master",
             property_line("DTSTART", start, zone), property_line("DTEND", start + length, zone),
             f"RRULE:{rule}"]
    used = set()
    for x in rng.sample(instances[1:], min(len(instances) - 1, rng.randint(0, 2))):
        used.add(x)
        lines.append(property_line("EXDATE", x, zone))
    if rng.random() < 0.4:
        extra = start + dt.timedelta(days=step * rng.randint(0, count) + rng.randint(1, step) if step > 1
                                     else count + rng.randint(1, 9))
        lines.append(property_line("RDATE", extra, zone))
    lines.append("END:VEVENT")
    free = [x for x in instances[1:] if x not in used]
    chosen = rng.sample(free, min(len(free), rng.randint(0, 3)))
    ranged = False
    for n, x in enumerate(sorted(chosen)):
        shift = dt.timedelta(days=rng.choice([-20, -2, -1, 0, 1, 2, 30]))
        if kind != "date":
            shift += dt.timedelta(minutes=rng.choice([0, 60, -90, 180]))
        extra = ""
        if future_ranges and not ranged and rng.random() < 0.3:
            extra, ranged = ";RANGE=THISANDFUTURE", True
        lines += ["BEGIN:VEVENT", "UID:series@example.com", "DTSTAMP:20250101T000000Z", f"SUMMARY:override{n}",
                  property_line("RECURRENCE-ID", x, zone, extra), property_line("DTSTART", x + shift, zone),
                  property_line("DTEND", x + shift + length, zone), "END:VEVENT"]
    head = ["BEGIN:VCALENDAR", "VERSION:2.0", "PRODID:-//example//compare//EN"]
    zones = vtimezone(zone).replace("\r\n", "\n").strip().split("\n") if zone and zone != "UTC" else []
    text = "\r\n".join(head + zones + lines + ["END:VCALENDAR"]) + "\r\n"
    low = dt.date(2025, 1, 1) + dt.timedelta(days=rng.randrange(0, 250))
    high = low + dt.timedelta(days=rng.choice([1, 7, 31, 400]))
    return text, low, high


def reference_occurrences(text, low, high):
    calendar = icalendar.Calendar.from_ical(text)
    found = recurring_ical_events.of(calendar).between(
        dt.datetime.combine(low, dt.time(), UTC), dt.datetime.combine(high, dt.time(), UTC))
    out = []
    for event in found:
        start = event["DTSTART"].dt
        end = event["DTEND"].dt if "DTEND" in event else start
        out.append(f"{stamp(start)}/{stamp(end)}/{event['SUMMARY']}")
    return out


def keeps_wall_length(ours, theirs, text):
    """Whether the files differ only in the ends of instances that cross a
    clock change, where DTEND gives an exact length (section 3.8.5.3)."""
    if "TZID=" not in text or len(ours) != len(theirs):
        return False
    pairs = [(a.split("/"), b.split("/")) for a, b in zip(ours, theirs) if a != b]
    return all(a[0] == b[0] and a[2] == b[2] and len(a[1]) == 16 for a, b in pairs) and all(
        abs((dt.datetime.strptime(a[1], "%Y%m%dT%H%M%SZ") - dt.datetime.strptime(b[1], "%Y%m%dT%H%M%SZ"))
            .total_seconds()) <= 3600 for a, b in pairs)


def compare_files(options, library, report):
    rng = random.Random(options.seed + 1)
    counts = collections.Counter()
    path = os.path.join(options.work, "case.ics")
    for i in range(options.cases // 4):
        future = i % 5 == 0
        text, low, high = make_file(rng, future)
        with open(path, "w", newline="") as f:
            f.write(text)
        answer = library.ask("file", path, f"{low:%Y%m%d}", f"{high:%Y%m%d}")
        ours = sorted(answer.split())
        try:
            theirs = sorted(reference_occurrences(text, low, high))
        except Exception as e:
            theirs = f"error: {type(e).__name__}: {e}"
        kind = "with RANGE=THISANDFUTURE" if "THISANDFUTURE" in text else "without ranges"
        if theirs == ours:
            counts[kind, "agree"] += 1
        elif not isinstance(theirs, str) and keeps_wall_length(ours, theirs, text):
            counts[kind, "differ only in the length across a clock change"] += 1
        else:
            counts[kind, "differ"] += 1
            report.write(f"FILE {i} {low} {high} ({kind})\n{text}  ours   {ours}\n  theirs {theirs}\n")
    print("files with EXDATE, RDATE and overrides, against recurring-ical-events:")
    for kind in ("without ranges", "with RANGE=THISANDFUTURE"):
        print(f"  {kind}: {counts[kind, 'agree']} agree, "
              f"{counts[kind, 'differ only in the length across a clock change']} differ only in that "
              f"recurring-ical-events keeps DTEND's wall-clock length across a clock change, "
              f"{counts[kind, 'differ']} differ otherwise")


# Parsing and writing.

PIECES = ["a", "b", " ", "é", "€", "𝄞", ",", ";", ":", "\\", "\"", "'", "^", "\n", "n", "=", "\t", "."]


def random_text(rng, forbid="", most=60):
    return "".join(rng.choice([p for p in PIECES if p not in forbid]) for _ in range(rng.randint(1, most)))


def random_calendar(rng):
    calendar = icalendar.Calendar()
    calendar.add("version", "2.0")
    calendar.add("prodid", "-//example//compare//EN")
    for n in range(rng.randint(1, 3)):
        event = icalendar.Event()
        event.add("uid", f"{n}-{rng.randrange(10**9)}@example.com")
        event.add("dtstamp", dt.datetime(2025, 1, 1, tzinfo=UTC))
        event.add("summary", random_text(rng))
        event.add("description", random_text(rng, most=300))
        event.add("location", random_text(rng))
        event.add("categories", [random_text(rng, most=10) for _ in range(rng.randint(1, 4))])
        start = dt.datetime(2025, rng.randint(1, 12), rng.randint(1, 28), rng.randrange(24), rng.randrange(60))
        kind = rng.choice(["date", "utc", "zoned", "floating"])
        if kind == "date":
            event.add("dtstart", start.date())
        elif kind == "utc":
            event.add("dtstart", start.replace(tzinfo=UTC))
        elif kind == "zoned":
            event.add("dtstart", start.replace(tzinfo=ZoneInfo(rng.choice(ZONES))))
        else:
            event.add("dtstart", start)
        event.add("duration", dt.timedelta(seconds=rng.randrange(-10**6, 10**6)))
        for _ in range(rng.randint(0, 3)):
            attendee = icalendar.vCalAddress(f"mailto:p{rng.randrange(99)}@example.com")
            attendee.params["CN"] = random_text(rng, forbid="", most=20)
            attendee.params["ROLE"] = "REQ-PARTICIPANT"
            event.add("attendee", attendee, encode=0)
        event.add("priority", rng.randrange(10))
        event.add("geo", (rng.randrange(-90000000, 90000000) / 10**6, rng.randrange(-180000000, 180000000) / 10**6))
        event.add("x-raw", "value")
        calendar.add_component(event)
    return calendar


def refold(rng, data):
    """Data unfolded and folded again at random octets, also inside characters."""
    lines = data.replace(b"\r\n ", b"").split(b"\r\n")
    out = bytearray()
    for line in lines:
        if not line:
            continue
        while len(line) > 1:
            n = rng.randint(1, 75)
            out += line[:n]
            line = line[n:]
            if line:
                out += b"\r\n" + rng.choice([b" ", b"\t"])
        out += line + b"\r\n"
    return bytes(out)


def reference_properties(data):
    """Python icalendar's reading of data, described as answer.sps does."""
    calendar = icalendar.Calendar.from_ical(data)
    out = []
    for component in calendar.walk():
        for name, value in component.property_items(recursive=False):
            if name in ("BEGIN", "END"):
                continue
            params = sorted(f"{k.upper()}={','.join(quoted(x) for x in (v if isinstance(v, list) else [v]))}"
                            for k, v in getattr(value, "params", {}).items() if k.upper() != "VALUE")
            out.append(f"{component.name}|{name}|{';'.join(params)}|{describe(name, value)}")
    return sorted(out)


def quoted(s):
    return "".join(f"\\{ord(c):X};" if c in "|\\;" or ord(c) < 32 else c for c in str(s))


def describe(name, value):
    if name == "CATEGORIES":
        return ",".join(quoted(c) for c in value.cats)
    if name == "GEO":
        return ",".join(repr(float(x)) for x in (value.latitude, value.longitude))
    if name in ("DTSTART", "DTSTAMP"):
        x = value.dt
        if isinstance(x, dt.datetime) and x.tzinfo and value.params.get("TZID"):
            return x.strftime("%Y%m%dT%H%M%S")
        return stamp(x)
    if name == "DURATION":
        return f"{int(value.dt.total_seconds())}s"
    if name == "PRIORITY":
        return str(int(value))
    return quoted(value)


def icalendar_drops(line):
    """Whether this is a property icalendar misreads: one with a backslash in a
    parameter, which it takes as an escape, or with a space or tab at either
    end of a parameter's value or beside an =, which it removes. Section 3.1
    makes all of them part of the value."""
    parts = line.split("|")
    if len(parts) != 4 or not parts[2]:
        return False
    params = parts[2]
    ends = ("=\\9;", "= ", "\\9;;ROLE", " ;ROLE", "\\9;=", " =", "=\\9;", "= ")
    return "\\5C;" in params or any(x in params for x in ends) or params.endswith(("\\9;", " "))


def compare_parsing(options, library, report):
    rng = random.Random(options.seed + 2)
    counts = collections.Counter()
    path = os.path.join(options.work, "parse.ics")
    out_path = os.path.join(options.work, "written.ics")
    for i in range(options.cases // 4):
        original = random_calendar(rng).to_ical()
        data = refold(rng, original)
        with open(path, "wb") as f:
            f.write(data)
        ours = sorted(library.ask("properties", path).split("\t"))
        library.ask("rewrite", path, out_path)
        with open(out_path, "rb") as f:
            written = f.read()
        # icalendar unfolds after decoding, so it is given its own folding.
        for what, theirs_data in (("reading", original), ("reading what it wrote", written)):
            try:
                theirs = reference_properties(theirs_data)
            except Exception as e:
                theirs = [f"error: {type(e).__name__}: {e}"]
            if theirs == ours:
                counts[what, "agree"] += 1
            elif all(icalendar_drops(line) for line in set(ours) - set(theirs)) and len(ours) == len(theirs):
                counts[what, "differ only in what icalendar drops from a parameter"] += 1
            else:
                counts[what, "differ"] += 1
                report.write(f"PARSE {i} {what}\n")
                for line in sorted(set(ours) ^ set(theirs))[:6]:
                    report.write(f"  {'ours  ' if line in ours else 'theirs'} {line!r}\n")
    print("files with random text and parameters, folded at random octets, against icalendar:")
    for what in ("reading", "reading what it wrote"):
        print(f"  {what}: {counts[what, 'agree']} agree, "
              f"{counts[what, 'differ only in what icalendar drops from a parameter']} differ only in the backslashes "
              f"and surrounding spaces icalendar drops from a parameter, {counts[what, 'differ']} differ otherwise")


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--scheme", required=True)
    parser.add_argument("--libdirs", required=True)
    parser.add_argument("--emacs", default="emacs")
    parser.add_argument("--emacs-lisp", default="")
    parser.add_argument("--emacs-cases", type=int, default=300)
    parser.add_argument("--libical", default="libical.so.3")
    parser.add_argument("--libical-python", default="/usr/bin/python3")
    parser.add_argument("--cases", type=int, default=4000)
    parser.add_argument("--seed", type=int, default=1)
    parser.add_argument("--work", required=True)
    options = parser.parse_args()
    library = Helper([options.scheme, "-q", "--libdirs", options.libdirs, "--program",
                      os.path.join(HERE, "answer.sps")])
    started = time.time()
    print(f"dateutil {dateutil.__version__}, icalendar {icalendar.__version__}, "
          f"recurring-ical-events {recurring_ical_events.__version__ if hasattr(recurring_ical_events, '__version__') else '?'}, "
          f"seed {options.seed}")
    with open(os.path.join(options.work, "disagreements.txt"), "w") as report:
        compare_rules(options, library, report)
        compare_files(options, library, report)
        compare_parsing(options, library, report)
    library.close()
    print(f"{time.time() - started:.0f} s; disagreements in {options.work}/disagreements.txt")


if __name__ == "__main__":
    main()
