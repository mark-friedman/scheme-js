// The inline caches V8 logged within a range of lines: each site's final
// state and the maps it saw, by kind, line, column and key.
import fs from 'fs';
const [file, from, to] = process.argv.slice(2);
const sites = new Map();
for (const line of fs.readFileSync(file, 'utf8').split('\n')) {
  if (!/^(Load|Store|KeyedLoad|KeyedStore|LoadGlobal|StoreGlobal)IC,/.test(line)) continue;
  const f = line.split(',');
  const [kind, , , ln, col, oldState, newState, map, key] = f;
  if (+ln < +from || +ln > +to) continue;
  const k = `${kind} ${ln}:${col} ${key}`;
  const s = sites.get(k) ?? { states: [], maps: new Set() };
  s.states.push(`${oldState}->${newState}`); s.maps.add(map);
  sites.set(k, s);
}
for (const [k, s] of [...sites].sort()) console.log(`${k.padEnd(38)} maps ${s.maps.size}  ${s.states.slice(-4).join(' ')}`);
