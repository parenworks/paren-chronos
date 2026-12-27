"""Release check: every zone and every change of clocks to 2100, against Python.

Run from any directory with Python 3.9+, zdump and SBCL. Exits 1 on a difference.
"""
import re, subprocess, sys
from datetime import datetime, timedelta, timezone
from pathlib import Path
from zoneinfo import ZoneInfo

ROOT = Path(__file__).resolve().parent.parent
ZONES = Path("/usr/share/zoneinfo")
UTC, EPOCH = timezone.utc, datetime(1970, 1, 1, tzinfo=timezone.utc)
UNIVERSAL = 2208988800
LISP = """(let (zone) (loop for op = (read *standard-input* nil) while op do
  (ecase op
    (:z (setf zone (paren-chronos/zones:find-zone (read))))
    (:o (format t "~D~%" (nth-value 4 (paren-chronos/zones:zone-time zone (read)))))
    (:l (multiple-value-call (function format) t "~D ~A~%"
          (paren-chronos/zones:zone-instant zone (read) (read) (read) :second (read)))))))"""


def changes(name):
    text = subprocess.run(["zdump", "-v", "-c", "1850,2101", name], capture_output=True, text=True).stdout
    for line in text.splitlines():
        m = re.search(r"\s+\w+ (\w+ +\d+ [\d:]+ \d{4}) UT = .* gmtoff=(-?\d+)$", line)
        if m:
            t = datetime.strptime(m[1], "%b %d %H:%M:%S %Y").replace(tzinfo=UTC)
            yield int((t - EPOCH).total_seconds()), int(m[2])


def main():
    data = (ZONES / "tzdata.zi").read_text().splitlines()
    names = [l.split()[1] for l in data if l.startswith("Z ") and "Factory" not in l]
    asked, wanted = [], []
    for name in names:
        asked.append(f':z "{name}"')
        with (ZONES / name).open("rb") as f:
            zone = ZoneInfo.from_file(f, key=name)
        rows = sorted(set(changes(name)))
        fixed = [int((datetime(y, m, 15, 12, tzinfo=UTC) - EPOCH).total_seconds()) for y in range(1890, 2101, 15) for m in (1, 7)]
        for t in [t for t, _ in rows] + fixed:
            asked.append(f":o {t + UNIVERSAL}")
            wanted.append((name, t, str(int((EPOCH + timedelta(seconds=t)).astimezone(zone).utcoffset().total_seconds()))))
        for (t0, a), (t1, b) in zip(rows, rows[1:]):
            if t1 != t0 + 1 or a == b or t1 < 0:
                continue
            lo, hi, kind = t1 + min(a, b), t1 + max(a, b), "SKIPPED" if b > a else "REPEATED"
            for clock, k in ((lo - 1, "UNIQUE"), (lo, kind), ((lo + hi) // 2, kind), (hi - 1, kind), (hi, "UNIQUE")):
                d = datetime(1970, 1, 1) + timedelta(seconds=clock)
                at = int((d.replace(tzinfo=zone).astimezone(UTC) - EPOCH).total_seconds()) + UNIVERSAL
                asked.append(f":l {d.toordinal()} {d.hour} {d.minute} {d.second}")
                wanted.append((name, d.isoformat(), f"{at} {k}"))
    run = subprocess.run(["sbcl", "--noinform", "--no-sysinit", "--no-userinit", "--non-interactive",
                          "--eval", "(require :asdf)", "--eval", f'(asdf:load-asd #p"{ROOT}/paren-chronos.asd")',
                          "--eval", "(let ((*standard-output* *error-output*)) (asdf:load-system \"paren-chronos/zones\"))",
                          "--eval", LISP], input="\n".join(asked), capture_output=True, text=True)
    got = run.stdout.splitlines()
    if len(got) != len(wanted):
        sys.exit(run.stderr[-2000:])
    bad = [(w, g) for w, g in zip(wanted, got) if w[2] != g]
    print(f"{data[0].lstrip('# ')}: {len(names)} zones, {len(wanted)} checks, {len(bad)} differences")
    for w, g in bad[:10]:
        print("  ", *w[:2], "expected", w[2], "got", g)
    sys.exit(bool(bad))


main()
