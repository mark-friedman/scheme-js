/**
 * Task 172's ceiling: library procedures inlined at their call sites.
 *
 * Builds each program ahead of time once per variant -- no switch, and
 * SJS_CEILING `all`, `ho` and `search` (`inlineCeiling` in
 * benchmarks/lib/r7rs_protocol.js, the macros in r7rs/inline_ceiling.scm) --
 * then times every variant at the same count, so that each holds the same
 * share of its first, unoptimized iterations: round by round, the variants of
 * a program one after another, their order rotated each round. Each run is
 * `node PROGRAM.mjs` with R7RS_COUNT set, as the stocktake's `sjs-ahead`
 * column runs it, and its time is the harness's own, from the program's CSV
 * line, which it prints only for a right answer.
 *
 *   node run.mjs <copy-dir> <work-dir> <out.jsonl> [rounds] [seconds]
 *
 * The count is the stocktake's per-iteration time for the program
 * (benchmarks/results/stock-2026-11-29.jsonl) scaled to `seconds`, 2 by default.
 */
import fs from 'fs';
import os from 'os';
import path from 'path';
import { spawnSync } from 'child_process';

const [C, WORK, OUT, ROUNDS = '5', SECONDS = '2'] = process.argv.slice(2);
const PROGRAMS = process.env.INLINE_PROGRAMS ? process.env.INLINE_PROGRAMS.split(',') : ['browse', 'compiler', 'conform', 'deriv', 'dynamic', 'earley', 'graphs', 'lattice', 'matrix',
  'mazefun', 'nboyer', 'nucleic', 'parsing', 'peval', 'puzzle', 'sboyer', 'scheme', 'sjscompiler', 'slatex', 'fib'];
const VARIANTS = process.env.INLINE_VARIANTS ? process.env.INLINE_VARIANTS.split(',') : ['base', 'all', 'ho', 'search'];

const { assembleAhead } = await import(path.join(C, 'benchmarks/lib/r7rs_protocol.js'));
const { selectBenchmarks } = await import(path.join(C, 'benchmarks/r7rs/manifest.js'));
const stock = fs.readFileSync(path.join(C, 'benchmarks/results/stock-2026-11-29.jsonl'), 'utf8').split('\n')
  .filter(Boolean).map((l) => JSON.parse(l)).filter((r) => r.type === 'cell' && r.column === 'sjs-ahead');

const log = (record) => fs.appendFileSync(OUT, JSON.stringify(record) + '\n');
log({ type: 'session', started: new Date().toISOString(), node: process.version, load: os.loadavg(),
  rounds: Number(ROUNDS), seconds: Number(SECONDS) });

// Build every variant of every program.
const built = {};
for (const name of PROGRAMS) {
  const bench = selectBenchmarks('full').find((b) => b.name === name);
  const perIteration = stock.find((r) => r.program === name).seconds;
  const count = Math.max(1, Math.round(Number(SECONDS) / perIteration));
  built[name] = { count, variants: {} };
  for (const v of VARIANTS) {
    const dir = path.join(WORK, v);
    fs.mkdirSync(dir, { recursive: true });
    const src = path.join(dir, `${name}.scm`), mjs = path.join(dir, `${name}.mjs`);
    if (v === 'base') delete process.env.SJS_CEILING; else process.env.SJS_CEILING = v;
    fs.writeFileSync(src, assembleAhead(bench.name, bench.params, 1, 'scheme-js-4-ahead', undefined,
      { countFromEnvironment: true }));
    delete process.env.SJS_CEILING;
    const b = spawnSync(process.execPath, ['repl.js', '--build', src, '-o', mjs], { cwd: C, encoding: 'utf8' });
    if (b.status !== 0) throw new Error(`${name} ${v}: ${b.stderr}`);
    built[name].variants[v] = mjs;
    log({ type: 'build', program: name, variant: v, count, bytes: fs.statSync(mjs).size });
  }
}

// Time them, interleaved.
for (let round = 0; round < Number(ROUNDS); round++) {
  for (const name of PROGRAMS) {
    const order = VARIANTS.map((_, i) => VARIANTS[(i + round) % VARIANTS.length]);
    for (const v of order) {
      const { count } = built[name];
      const r = spawnSync(process.execPath, [built[name].variants[v]],
        { cwd: path.join(C, 'benchmarks/r7rs'), encoding: 'utf8', env: { ...process.env, R7RS_COUNT: String(count) } });
      const line = /\+!CSVLINE!\+[^,]*,[^,]*,([0-9.]+)/.exec(r.stdout);
      log({ type: 'run', program: name, variant: v, round, count, seconds: line ? Number(line[1]) : null,
        error: line ? null : (r.stdout + r.stderr).split('\n').filter(Boolean).slice(-2).join(' | '),
        load: os.loadavg()[0] });
    }
  }
}
log({ type: 'done', finished: new Date().toISOString() });
