Run at commit e62530a (the bake-off's own) in a temporary worktree, with experiments/stage2a/variance.js copied in; Node v24.11.1, Apple M1 Pro; 2026-11-07.

Stage 2a bake-off, 20 processes, each the median of 7 runs a benchmark

| Benchmark | A ms | B ms | B/A | interpreter ms | correct |
|---|---|---|---|---|---|
| fib | 16.19 (16.07-17.37) | 5.13 (5.10-5.19) | 0.32 (0.30-0.32) | 138.84 (137.31-141.95) | yes |
| tak | 4.70 (4.67-4.93) | 1.45 (1.43-1.53) | 0.31 (0.30-0.32) | 47.26 (46.33-48.67) | yes |
| oddeven | 2.73 (2.70-2.82) | 2.68 (2.67-2.81) | 0.98 (0.96-1.02) | 47.75 (46.29-48.93) | yes |
| nqueens | 2.26 (2.21-2.57) | 1.18 (1.17-1.29) | 0.53 (0.46-0.56) | 52.89 (52.13-54.30) | yes |
| ctak | 9.05 (8.96-9.53) | 10.98 (10.87-11.69) | 1.21 (1.14-1.30) | 103.17 (101.60-104.59) | yes |
| contfib | 2.79 (2.76-2.89) | 4.10 (4.05-4.28) | 1.47 (1.43-1.53) | 31.13 (29.03-32.05) | yes |
| btsearch | 6.02 (5.88-6.16) | 8.79 (8.70-8.93) | 1.45 (1.42-1.50) | 153.57 (151.32-156.89) | yes |
| threads | 17.54 (16.15-19.77) | 11.13 (10.88-13.68) | 0.64 (0.55-0.79) | 124.41 (121.33-127.18) | yes |

Geometric mean over the interpreter, A: median 13.0x, processes 12.6-13.2x, 95% interval of the median 12.9-13.0x
Geometric mean over the interpreter, B: median 17.7x, processes 17.3-18.0x, 95% interval of the median 17.6-17.7x
B over A: median 1.36x, processes 1.33-1.40x
Generated code: A 23244 bytes, B 95008 bytes (B/A 4.09)
