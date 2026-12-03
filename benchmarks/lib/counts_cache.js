/**
 * @fileoverview Persistent repetition-count cache (`benchmarks/cache/counts.json`)
 * keyed by hardware/Node profile, execution mode, and target duration.
 *
 * Reusing calibrated counts eliminates 3–4 cold Node calibration spawns per
 * benchmark on inner-loop and task runs while ensuring baseline A and candidate
 * B execute identical repetition counts.
 */

import fs from 'fs';
import os from 'os';
import path from 'path';
import { hardwareProfileKey } from './fast_harness_logic.js';

/** Current cache schema version. */
const CACHE_VERSION = 1;

/**
 * Returns the hardware/engine profile key for the current host.
 * @returns {string}
 */
export function currentHardwareProfile() {
  const cpus = os.cpus();
  return hardwareProfileKey({
    platform: os.platform(),
    arch: os.arch(),
    cpuModel: cpus[0]?.model ?? 'unknown',
    nodeVersion: process.versions.node
  });
}

/**
 * Loads the repetition-count cache from disk, or returns an empty structure if
 * absent or invalid.
 * @param {string} cachePath - Absolute path to `counts.json`.
 * @returns {Object}
 */
export function loadCountsCache(cachePath) {
  try {
    const raw = fs.readFileSync(cachePath, 'utf8');
    const parsed = JSON.parse(raw);
    if (parsed && parsed.version === CACHE_VERSION && parsed.profiles && typeof parsed.profiles === 'object') {
      return parsed;
    }
  } catch (e) {
    if (e.code !== 'ENOENT') {
      // Corrupt or stale cache starts fresh rather than aborting a run.
    }
  }
  return { version: CACHE_VERSION, profiles: {} };
}

/**
 * Atomically persists the repetition-count cache to disk.
 * @param {string} cachePath - Absolute path to `counts.json`.
 * @param {Object} cache - Cache structure returned by `loadCountsCache`.
 */
export function saveCountsCache(cachePath, cache) {
  const dir = path.dirname(cachePath);
  fs.mkdirSync(dir, { recursive: true });
  const tmpPath = `${cachePath}.${process.pid}.${Date.now()}.tmp`;
  fs.writeFileSync(tmpPath, JSON.stringify(cache, null, 2) + '\n', 'utf8');
  fs.renameSync(tmpPath, cachePath);
}

/**
 * Looks up a cached repetition count entry, if present.
 * @param {Object} cache - Cache object.
 * @param {string} profileKey - Hardware profile key.
 * @param {string} mode - Execution mode (e.g. `'upfront'`, `'tier'`, `'interp'`).
 * @param {number} targetSeconds - Target measurement duration.
 * @param {string} name - Benchmark name.
 * @returns {{count: number, secondsPerIter: (number|null), updatedAt: string}|null}
 */
export function getCachedCount(cache, profileKey, mode, targetSeconds, name) {
  const entry = cache?.profiles?.[profileKey]?.[mode]?.[String(targetSeconds)]?.[name];
  if (!entry || !Number.isFinite(entry.count) || entry.count < 1) return null;
  return entry;
}

/**
 * Updates a cached repetition count entry in memory.
 * @param {Object} cache - Cache object.
 * @param {string} profileKey - Hardware profile key.
 * @param {string} mode - Execution mode.
 * @param {number} targetSeconds - Target measurement duration.
 * @param {string} name - Benchmark name.
 * @param {{count: number, secondsPerIter: (number|null)}} entry - Calibration data.
 */
export function setCachedCount(cache, profileKey, mode, targetSeconds, name, entry) {
  if (!cache.profiles) cache.profiles = {};
  if (!cache.profiles[profileKey]) cache.profiles[profileKey] = {};
  if (!cache.profiles[profileKey][mode]) cache.profiles[profileKey][mode] = {};
  const targetKey = String(targetSeconds);
  if (!cache.profiles[profileKey][mode][targetKey]) cache.profiles[profileKey][mode][targetKey] = {};
  cache.profiles[profileKey][mode][targetKey][name] = {
    count: entry.count,
    secondsPerIter: entry.secondsPerIter ?? null,
    updatedAt: new Date().toISOString()
  };
}
