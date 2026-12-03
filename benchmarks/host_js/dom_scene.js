/**
 * @fileoverview Virtual DOM + mock Canvas 2D host workload (`dom-scene`).
 *
 * Exports:
 *   - `createMockCanvas()` shared by both plain-JS and Scheme-JS runs
 *   - `runPlainJs(frames)` idiomatic ES6 baseline producing the same checksum
 */

/**
 * Creates a deterministic mock Canvas 2D context & DOM style sink.
 * @returns {Object}
 */
export function createMockCanvas() {
  let acc = 0;
  let fills = 0;
  const mod = 1000000007;
  return {
    globalAlpha: 1,
    fillStyle: '#000000',
    save() {
      acc = (acc + 7) % mod;
    },
    restore() {
      acc = (acc + 11) % mod;
    },
    applyStyle(style) {
      if (style && typeof style.alpha === 'number') {
        this.globalAlpha = style.alpha;
      }
      if (style && typeof style.fill === 'string') {
        this.fillStyle = style.fill;
      }
      acc = (acc + this.fillStyle.length + (this.globalAlpha | 0)) % mod;
    },
    fillRect(x, y, w, h) {
      fills++;
      acc = (acc + (x * 3) + (y * 5) + (w * 7) + (h * 11)) % mod;
    },
    score() {
      return (acc + fills) % mod;
    }
  };
}

class SceneNode {
  constructor(x, y) {
    this.x = x;
    this.y = y;
  }
  translate(dx, dy) {
    this.x = (this.x + dx) % 1024;
    this.y = (this.y + dy) % 768;
  }
}

class SpriteNode extends SceneNode {
  constructor(x, y, vx, vy, w, h) {
    super(x, y);
    this.vx = vx;
    this.vy = vy;
    this.w = w;
    this.h = h;
  }
  step() {
    this.translate(this.vx, this.vy);
  }
}

/**
 * Plain-JS baseline for `dom-scene`.
 * @param {number} frames
 * @returns {number}
 */
export function runPlainJs(frames) {
  const ctx = createMockCanvas();
  const nodeCount = 24;
  const nodes = [];
  for (let i = 0; i < nodeCount; i++) {
    nodes.push(new SpriteNode(i * 17, i * 13, 3 + (i % 5), 2 + (i % 7), 12 + (i % 4), 10 + (i % 3)));
  }

  for (let f = 0; f < frames; f++) {
    ctx.save();
    for (let i = 0; i < nodeCount; i++) {
      const node = nodes[i];
      node.step();
      ctx.applyStyle({ fill: (i & 1) === 0 ? '#38bdf8' : '#a78bfa', alpha: 1 + (i & 1) });
      ctx.fillRect(node.x, node.y, node.w, node.h);
    }
    ctx.restore();
  }
  return ctx.score();
}
