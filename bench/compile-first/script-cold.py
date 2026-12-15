from pathlib import Path
import csv, os, re, statistics, subprocess, sys, tempfile, time
root = Path(__file__).resolve().parent
workload = Path(sys.argv[1]).resolve()
rows = []
with (root / "script-cold.csv").open("w") as out:
    writer = csv.writer(out, lineterminator="\n")
    writer.writerow(["pair", "binary", "ready_s", "first_result_s", "two_calls_exit_s", "so_count"])
    for i in range(8):
        order = ["baseline", "lean"]
        if i % 2:
            order.reverse()
        for label in order:
            with tempfile.TemporaryDirectory(dir=root) as cache:
                env = dict(os.environ, JOLT_CACHE_DIR=cache, JOLT_NO_USER_DEPS="1",
                           JOLT_BUILD_CACHE_DIR=str(Path(cache) / "build"))
                for key in ("JOLT_ON_DEMAND", "JOLT_AOT_CACHE", "EXPERIMENT_MEMO"):
                    env.pop(key, None)
                start = time.perf_counter()
                with subprocess.Popen([root / label, "script", "measure.clj", "42", "1"],
                                      stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True,
                                      cwd=workload, env=env) as p:
                    assert p.stdout.readline().strip() == "workload-ready"
                    ready = time.perf_counter()
                    for k in range(2):
                        p.stdin.write("run\n")
                        p.stdin.flush()
                        line = p.stdout.readline().strip()
                        if k == 0:
                            first = time.perf_counter()
                        assert re.fullmatch(r"\[986453 \d+\]", line), line
                    p.stdin.close()
                    assert p.wait(timeout=10) == 0
                end = time.perf_counter()
                row = [i+1, label, *(round(t-start, 5) for t in (ready,first,end)), len(list(Path(cache).rglob("*.so")))]
                writer.writerow(row)
                out.flush()
                rows.append(row)
                print(row, flush=True)
for label in ("baseline","lean"):
    print(label, [statistics.median(row[k] for row in rows if row[1]==label) for k in (2,3,4)])
