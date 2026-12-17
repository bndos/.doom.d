"""Track native process resources and confirm the same Emacs process survives the soak."""

import json
import pathlib
import subprocess
import sys
import time

root, client, socket, seconds = sys.argv[1:]
root = pathlib.Path(root)
pid = (root / "emacs.pid").read_text().strip()
beginning = time.monotonic()
deadline = beginning + int(seconds)
rss_samples = []
with (root / "rss.tsv").open("a") as log:
    while True:
        tick = time.monotonic()
        resources = subprocess.check_output(
            ["ps", "-p", pid, "-o", "time=,%cpu=,rss="], text=True, timeout=5,
        ).strip().split()
        assert len(resources) == 3, f"Emacs process {pid} disappeared"
        rss_samples.append(int(resources[2]))
        print(round(tick - beginning, 2), *resources, sep="\t", file=log, flush=True)
        if tick >= deadline:
            break
        if round((tick - beginning) / 60) % 5 == 0:
            result = subprocess.check_output(
                [client, "--socket-name", socket, "--eval",
                 "(progn (stress-resource-sample) (emacs-pid))"],
                text=True, timeout=10,
            )
            assert result.strip() == pid
        time.sleep(min(60, max(0, deadline - time.monotonic())))

load = json.loads((root / "load.log").read_text().splitlines()[-1])
print(json.dumps({"load": load, "soak_seconds": round(time.monotonic() - beginning, 2),
                  "rss_samples": len(rss_samples), "max_rss_kib": max(rss_samples),
                  "final_rss_kib": rss_samples[-1]}), flush=True)
