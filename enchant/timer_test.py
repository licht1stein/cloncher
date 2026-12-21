"""Compare the host Timer with a ledger of unpaused time intervals."""

from itertools import product
from pathlib import Path
from runpy import run_path
from unittest.mock import patch


Timer = run_path(str(Path(__file__).parent / "host" / "timer"))["Timer"]
SECOND = 10**9


def display(ns, fractions=False):
    hours, seconds = divmod(ns // SECOND, 3600)
    text = f"{seconds // 60:02}:{seconds % 60:02}"
    if hours:
        text = f"{hours}:{text}"
    if fractions:
        text += f".{ns % SECOND // 10**7:02}"
    return text


def check(trace, delays, seconds=0):
    kind = "countdown" if seconds else "stopwatch"
    now = 123 * SECOND
    timer = Timer({"focus": kind, "seconds": seconds}, now)
    phase = "running"
    intervals, marks = [], []
    for step, (op, delay) in enumerate(zip(trace, delays), 1):
        now += delay
        stale = op.startswith("stale-")
        request = {
            "focus": op.removeprefix("stale-"),
            "id": "old" if stale else "current",
        }
        timer.update(now, None if op == "tick" else request)

        if phase == "running":
            intervals.append(delay)
        if seconds and sum(intervals) >= seconds * SECOND:
            phase = "finished"
        if op == "restart":
            intervals.clear()
            marks.clear()
            phase = "running"
        elif op in ("close", "stop"):
            phase = "closed"
        elif op == "lap" and not seconds and phase == "running":
            marks.append(sum(intervals))
        else:
            phase = {
                ("running", "pause"): "paused",
                ("paused", "resume"): "running",
            }.get((phase, op), phase)

        elapsed = sum(intervals)
        shown = elapsed
        if seconds:
            elapsed = min(elapsed, seconds * SECOND)
            shown = seconds * SECOND - elapsed // SECOND * SECOND
        laps = [
            [i, display(end - start, True), display(end, True)]
            for i, (start, end) in enumerate(zip([0] + marks, marks), 1)
        ]
        expected = dict(
            id="current",
            kind=kind,
            label=kind.capitalize(),
            phase=phase,
            digits=display(shown),
            laps=laps,
        )
        assert timer.spent == elapsed, (trace[:step], timer.spent, elapsed)
        assert timer.status() == expected, (trace[:step], timer.status(), expected)
        if phase == "closed":
            break
    return step


if __name__ == "__main__":
    with patch("uuid.uuid4", return_value="current"):
        # Cross a centisecond, a second and an hour; include simultaneous laps.
        delays = [9_999_999, 1, 0, 990_000_000, 3600 * SECOND + 1]
        ops = ("tick", "pause", "resume", "restart", "lap", "stale-lap")
        steps = sum(check(trace, delays) for trace in product(ops, repeat=len(delays)))
        for op in ("pause", "resume", "restart", "close", "stop"):
            steps += check(
                [
                    "lap",
                    "stale-" + op,
                    "pause",
                    "stale-" + op,
                    "resume",
                    "lap",
                    "close",
                ],
                [SECOND] * 7,
            )
        steps += check(["pause", "stop"], [SECOND, SECOND])
        print(f"{steps} stopwatch transitions passed")

        # Expiration wins over pause at and after the deadline.
        for delta in (-1, 0, 1):
            check(
                ["lap", "pause", "tick", "resume", "tick", "restart", "close"],
                [SECOND, SECOND + delta, SECOND, SECOND, 1, SECOND, SECOND],
                seconds=2,
            )
        print("3 countdown boundary traces passed")
