"""Run independent, read-only status commands concurrently. No shell or disk cache."""

from concurrent.futures import ThreadPoolExecutor
import json
import subprocess
import sys


def probe(argv):
    try:
        result = subprocess.run(
            ["timeout", "-k", "1", "4", *argv],
            stdin=subprocess.DEVNULL,
            stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL,
        )
        return (
            result.stdout.decode("utf-8", "replace") if result.returncode == 0 else ""
        )
    except OSError:
        return ""


if __name__ == "__main__":
    with ThreadPoolExecutor(max_workers=8) as pool:
        print(
            json.dumps(
                list(pool.map(probe, json.loads(sys.argv[1]))), ensure_ascii=False
            )
        )
