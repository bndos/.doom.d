"""Summarize each GUI probe with nearest-rank percentiles in milliseconds."""

import json
import math
import pathlib
import sys

path = pathlib.Path(sys.argv[1])
for probe, line in enumerate(path.read_text().splitlines(), start=1):
    samples = json.loads(line)
    if not samples:
        continue
    for view, rows in (("all", samples),
                       ("typing", [sample for sample in samples if not sample["dashboard"]]),
                       ("dashboard", [sample for sample in samples if sample["dashboard"]])):
        for start in ("scheduled", "enqueued"):
            values = sorted(
                1000 * (sample["handled"] - sample[start])
                for sample in rows if isinstance(sample[start], (float, int))
            )
            if values:
                p50, p95, slowest = (round(values[math.ceil(len(values) * q) - 1], 2)
                                     for q in (0.5, 0.95, 1))
                print(json.dumps({"probe": probe, "view": view, "start": start,
                                  "samples": len(values), "p50_ms": p50, "p95_ms": p95,
                                  "max_ms": slowest}))
