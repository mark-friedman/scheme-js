/**
 * @fileoverview JS <-> Scheme callback, `Array.prototype.map`, error/parameter,
 * and `async`/`Promise` benchmark (`event-loop`).
 *
 * Exports:
 *   - `makeEventDriver()` shared host harness driving 0..3-arg callbacks + `.map`
 *   - `runPlainJs(events)` equivalent idiomatic async ES6 baseline
 */

const MOD = 1000000007;

/**
 * Creates a host driver that invokes 0-, 1-, 2-, and 3-argument callbacks plus
 * `Array.prototype.map` from JS, mirroring DOM/event-loop traffic.
 * @returns {Object}
 */
export function makeEventDriver() {
  const payload = [1, 2, 3, 4, 5, 6, 7, 8];
  return {
    dispatchCallbacks(events, onTick, onMove, onScore) {
      let acc = 0;
      for (let i = 0; i < events; i++) {
        acc = (acc + onTick()) % MOD;
        const m = onMove(i, i % 7);
        acc = (acc + m + onScore(i, m, i % 5)) % MOD;
        if ((i & 7) === 0) {
          const mapped = payload.map(onMove);
          for (let j = 0; j < mapped.length; j++) {
            acc = (acc + mapped[j]) % MOD;
          }
        }
      }
      return acc;
    }
  };
}

/**
 * Plain-JS baseline for `event-loop`.
 * @param {number} events
 * @returns {Promise<number>}
 */
export async function runPlainJs(events) {
  const driver = makeEventDriver();
  let eventWeight = 3;

  const onTick = () => 1;
  const onMove = (x, dy) => (x * 2 + (dy || 0)) % 997;
  const onScore = (id, pos, bonus) => {
    const prev = eventWeight;
    eventWeight = 5;
    try {
      if ((id % 13) === 0) {
        throw new Error('transient');
      }
      return (pos * eventWeight + bonus) % 10007;
    } catch (e) {
      return 1;
    } finally {
      eventWeight = prev;
    }
  };

  const syncAcc = driver.dispatchCallbacks(events, onTick, onMove, onScore);

  const stepAsync = async (x) => {
    const a = await Promise.resolve(x + 1);
    const b = await Promise.resolve(a * 2);
    return b % 997;
  };

  const asyncRounds = Math.max(10, Math.floor(events / 20));
  const promises = [];
  for (let i = 0; i < asyncRounds; i++) {
    promises.push(stepAsync(i));
  }
  const vals = await Promise.all(promises);
  let asyncSum = 0;
  for (let i = 0; i < vals.length; i++) {
    asyncSum = (asyncSum + vals[i]) % MOD;
  }
  return (syncAcc + asyncSum) % MOD;
}
