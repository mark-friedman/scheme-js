# Checking a stocktake before writing it up

A stocktake runs for hours on a machine that is also in use, and the 2026-10-12 one needed three
rounds of re-measuring before its figures could be trusted. These checks find what needed it.

## While it runs: a log of the machine

Started beside the comparison, in the background, this records the load average, swap and the
largest process every 30 seconds until the comparison ends:

```
L=<scratchpad>/memory.log; while pgrep -f "compare_r7rs.js --columns stock" >/dev/null; do
  echo "$(date -u +%H:%M:%S) $(sysctl -n vm.loadavg) $(sysctl -n vm.swapusage) | $(ps -Ao rss,comm -r -m | sed -n 2p)" >> $L
  sleep 30
done
```

It is how the first stocktake found that a timed-out Gambit build of `compiler` had GCC's `cc1` in
swap at 16 GB.

## After it: load per program

Every `run` record carries `load`, the one-minute load average when the run finished, and `at`.
Summarise them per program:

```
python3 - <<'EOF'
import json, collections
runs = [json.loads(l) for l in open('benchmarks/results/stock-<date>.jsonl') if '"type":"run"' in l]
by = collections.OrderedDict()
for r in runs: by.setdefault(r['program'], []).append(r)
for p, rs in by.items():
    ls = sorted(r['load'] for r in rs)
    print(f"{p:12} {rs[0]['at'][11:19]}-{rs[-1]['at'][11:19]} load {ls[0]:.1f} / {ls[len(ls)//2]:.1f} / {ls[-1]:.1f}")
EOF
```

What counts as quiet depends on the machine: the first stocktake's 10-core M1 Pro idled at 1.5 to
3.5. The comparison warns before a program when the load is above `--max-load`, by default half
the cores. A program whose runs rose well above the quiet level is measured again, in a quiet stretch:

```
caffeinate -i node benchmarks/compare_r7rs.js --columns stock --profile full --only a,b,c \
  --out <records> --resume --again --markdown <report> --lips <path>
```

If its figures come back the same within a few percent, the load did not touch them, and that is
worth saying. `slatex` raises the load itself: macOS indexes the thousands of files it writes. The
first stocktake measured it three times and got the same figures each time.

## Cells to look at

From the records, the latest `cell` per program and column:

- **A time and an error together.** The harness takes a run that reports an error as no
  measurement, so this should not happen. If it does, the error says what was wrong with the
  configuration, as when its check reported a library procedure bound under a program's name as
  the program's code compiled.
- **`failed` where the last stocktake ran.** A regression, or a harness fault. Run it alone:
  `node benchmarks/lib/r7rs_worker.js '{"name":"<program>","params":null,"count":1,"mode":"interp"}'`.
  The modes are in `benchmarks/lib/r7rs_harness.js`.
- **`no build`.** Report it with its reason. Don't raise build limits without bound: a C build
  that runs out of memory takes the machine with it.
- **`over budget`.** Usually a program an implementation is slow at, such as `equal` everywhere
  interpreted, or anything under LIPS, which is expected. Under one of ours, where the last
  stocktake finished it, it is news.
- **`spread` above 1.15 or `lowResolution`.** These are marked `*` in the report. Several in one
  program point back at the load log.

## What to compare

Each column calibrates its own count, and a figure is a run's time divided by it. For most programs
that is the time an iteration; for one whose run has a large part that is not per iteration --
`compiler` and `sjscompiler`, whose first iterations warm thousands of procedures, and under the tier
compile them -- it is not, and two columns that chose different counts cannot be compared by it. Before
calling one of ours slower than another on such a program, time both at the same two counts and compare
the slopes (`benchmarks/results/compiler-counts-2026-10-18/counts.sh`; R155, R166).

Set the new report beside the last one's tables in `docs/r7rs_benchmark_results.md`:

- the progression;
- each group's per-class ratios;
- coverage;
- the tier against compiling up front, which task 112 followed.

Say what moved and by how much, class by class. A change within a few percent on one machine is
noise unless it holds across a class.
