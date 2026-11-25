// The samples the plot page keeps: the simulator's motor positions as received, with their derivatives taken here.
// Samples are kept in fixed-size chunks of consecutive sequences, and each chunk carries a min/max pyramid of its
// values, so a view of any span reads a few points per pixel however many samples it covers.

export const AXES = ["X", "Y", "Z", "E"] as const;
export const AXIS_COUNT = AXES.length;

export const ORDERS = [
  { title: "Position", unit: "mm" },
  { title: "Velocity", unit: "mm/s" },
  { title: "Acceleration", unit: "mm/s²" },
  { title: "Jerk", unit: "mm/s³" },
  { title: "Snap", unit: "mm/s⁴" },
  { title: "Crackle", unit: "mm/s⁵" },
] as const;
export const ORDER_COUNT = ORDERS.length;

// Series are numbered order-major: position X, Y, Z, E, then velocity X, Y, Z, E, and so on.
export const SERIES_COUNT = ORDER_COUNT * AXIS_COUNT;

export function seriesIndex(order: number, axis: number): number {
  return order * AXIS_COUNT + axis;
}

// Each derivative is a backward difference over this many samples, as in the simulator's telemetry. Over single
// samples, the fifth difference amplifies position rounding enough to swamp the crackle being plotted.
const DERIVATIVE_STEP = 5;

const CHUNK_BITS = 14;
const CHUNK_SIZE = 1 << CHUNK_BITS;
// The finest pyramid level, in blocks of 2 ** FIRST_LEVEL samples. Views finer than that read the samples.
const FIRST_LEVEL = 3;

export interface SeriesView {
  // Times in seconds, and for each series its values at those times. A null value breaks the line, at gaps and
  // where a derivative has too few samples behind it.
  x: number[];
  y: (number | null)[][];
}

export interface PathView {
  x: (number | null)[];
  y: (number | null)[];
  // The sequence of each point, or NaN at the breaks between runs of consecutive samples.
  sequence: number[];
}

type Extent = { lo: number; hi: number };

// Takes the derivatives of a run of consecutive samples, in the same floating-point steps as the simulator's
// telemetry, so both give identical values for identical positions.
class Differencer {
  // For each order below crackle and each axis, the last DERIVATIVE_STEP values, indexed by sequence modulo the step.
  private readonly history = new Float64Array((ORDER_COUNT - 1) * AXIS_COUNT * DERIVATIVE_STEP);
  private count = 0;

  constructor(private readonly period: number) {}

  restart() {
    this.count = 0;
  }

  // Write the next sample's position and derivatives into out, which is indexed by series. A derivative is NaN until
  // the run holds enough samples to take it.
  next(position: Float64Array, out: Float64Array) {
    const slot = this.count % DERIVATIVE_STEP;
    for (let axis = 0; axis < AXIS_COUNT; axis++) {
      let value = position[axis];
      out[axis] = value;
      for (let order = 1; order < ORDER_COUNT; order++) {
        const index = ((order - 1) * AXIS_COUNT + axis) * DERIVATIVE_STEP + slot;
        const derived = this.count >= order * DERIVATIVE_STEP ? (value - this.history[index]) / this.period : NaN;
        this.history[index] = value;
        out[seriesIndex(order, axis)] = derived;
        value = derived;
      }
    }
    this.count++;
  }
}

class Chunk {
  // values[series * CHUNK_SIZE + i] is the value of the series at sequence firstSequence + i.
  readonly values = new Float32Array(SERIES_COUNT * CHUNK_SIZE);
  // levels[l] covers blocks of 2 ** (FIRST_LEVEL + l) samples. For series s and block b, element
  // (s * blocks + b) * 2 is the block's minimum and the next element its maximum. Missing values are left out, so a
  // block with none has a minimum of +Infinity.
  private readonly levels: Float32Array[] = [];
  private readonly reducedBlocks: number[] = [];
  length = 0;

  constructor(readonly firstSequence: number) {
    for (let level = FIRST_LEVEL; level <= CHUNK_BITS; level++) {
      this.levels.push(new Float32Array(SERIES_COUNT * (CHUNK_SIZE >> level) * 2));
      this.reducedBlocks.push(0);
    }
  }

  get lastSequence(): number {
    return this.firstSequence + this.length - 1;
  }

  get full(): boolean {
    return this.length === CHUNK_SIZE;
  }

  push(sample: Float64Array) {
    for (let s = 0; s < SERIES_COUNT; s++) {
      this.values[s * CHUNK_SIZE + this.length] = sample[s];
    }
    this.length++;
  }

  // Extend the pyramid over the blocks completed since the last call.
  reduce() {
    for (let l = 0; l < this.levels.length; l++) {
      const level = FIRST_LEVEL + l;
      const blocks = CHUNK_SIZE >> level;
      const completed = this.length >> level;
      const out = this.levels[l];
      for (let block = this.reducedBlocks[l]; block < completed; block++) {
        for (let s = 0; s < SERIES_COUNT; s++) {
          const k = (s * blocks + block) * 2;
          if (l === 0) {
            const base = s * CHUNK_SIZE + (block << level);
            let lo = Infinity;
            let hi = -Infinity;
            for (let i = 0; i < 1 << level; i++) {
              const value = this.values[base + i];
              if (value < lo) lo = value;
              if (value > hi) hi = value;
            }
            out[k] = lo;
            out[k + 1] = hi;
          } else {
            const below = this.levels[l - 1];
            const j = (s * blocks * 2 + block * 2) * 2;
            out[k] = Math.min(below[j], below[j + 2]);
            out[k + 1] = Math.max(below[j + 1], below[j + 3]);
          }
        }
      }
      this.reducedBlocks[l] = completed;
    }
  }

  // Widen extent by series s over block `block` of 2 ** level samples, which may be the incomplete last block.
  widenByBlock(level: number, s: number, block: number, extent: Extent) {
    const l = level - FIRST_LEVEL;
    if (block < this.reducedBlocks[l]) {
      const k = (s * (CHUNK_SIZE >> level) + block) * 2;
      extent.lo = Math.min(extent.lo, this.levels[l][k]);
      extent.hi = Math.max(extent.hi, this.levels[l][k + 1]);
    } else {
      this.widenBySamples(s, block << level, Math.min(this.length, (block + 1) << level) - 1, extent);
    }
  }

  // Widen extent by series s over the samples first .. last of this chunk, reading the coarsest blocks that fit.
  widenByRange(s: number, first: number, last: number, extent: Extent) {
    let i = first;
    while (i <= last) {
      let l = this.levels.length - 1;
      for (; l >= 0; l--) {
        const level = FIRST_LEVEL + l;
        if ((i & ((1 << level) - 1)) === 0 && i + (1 << level) - 1 <= last && i >> level < this.reducedBlocks[l]) {
          break;
        }
      }
      if (l < 0) {
        this.widenBySamples(s, i, i, extent);
        i++;
      } else {
        this.widenByBlock(FIRST_LEVEL + l, s, i >> (FIRST_LEVEL + l), extent);
        i += 1 << (FIRST_LEVEL + l);
      }
    }
  }

  private widenBySamples(s: number, first: number, last: number, extent: Extent) {
    const base = s * CHUNK_SIZE;
    for (let i = first; i <= last; i++) {
      const value = this.values[base + i];
      if (value < extent.lo) extent.lo = value;
      if (value > extent.hi) extent.hi = value;
    }
  }
}

export class SampleStore {
  private chunks: Chunk[] = [];
  private differencer = new Differencer(1);
  private readonly position = new Float64Array(AXIS_COUNT);
  private readonly sample = new Float64Array(SERIES_COUNT);
  private epoch = -1;
  private nextSequence = 0;
  samplePeriod = 0;

  // Samples older than this, behind the newest one, are dropped a chunk at a time.
  constructor(private readonly retentionSeconds: number) {}

  // Add samples from the simulator: count positions per axis from firstSequence on, in the given epoch. Returns true
  // if the epoch changed, which drops every kept sample first, since sequences restart in each epoch.
  append(
    epoch: number,
    samplePeriod: number,
    firstSequence: number,
    positions: Float64Array[],
    count: number,
  ): boolean {
    let restarted = false;
    if (epoch !== this.epoch || samplePeriod !== this.samplePeriod) {
      this.chunks = [];
      this.epoch = epoch;
      this.samplePeriod = samplePeriod;
      this.differencer = new Differencer(samplePeriod * DERIVATIVE_STEP);
      this.nextSequence = firstSequence;
      restarted = true;
    }

    // The stream asks for the samples after the last one it has, so overlap would be a server error. Skip it rather
    // than store a sequence twice.
    const skip = Math.max(0, this.nextSequence - firstSequence);
    if (skip >= count) return restarted;
    if (firstSequence + skip !== this.nextSequence) {
      // A gap: the simulator dropped samples before they were read. Derivatives can not be taken across it.
      this.differencer.restart();
    }

    const firstTouched = Math.max(0, this.chunks.length - 1);
    let chunk: Chunk | undefined = this.chunks[this.chunks.length - 1];
    for (let i = skip; i < count; i++) {
      const sequence = firstSequence + i;
      if (!chunk || chunk.full || chunk.lastSequence + 1 !== sequence) {
        chunk = new Chunk(sequence);
        this.chunks.push(chunk);
      }
      for (let axis = 0; axis < AXIS_COUNT; axis++) {
        this.position[axis] = positions[axis][i];
      }
      this.differencer.next(this.position, this.sample);
      chunk.push(this.sample);
    }
    for (let c = firstTouched; c < this.chunks.length; c++) {
      this.chunks[c].reduce();
    }
    this.nextSequence = firstSequence + count;

    const oldestKept = this.nextSequence - Math.ceil(this.retentionSeconds / samplePeriod);
    while (this.chunks.length > 1 && this.chunks[0].lastSequence < oldestKept) {
      this.chunks.shift();
    }
    return restarted;
  }

  // Drop every kept sample. Samples that arrive later continue the same run, so their derivatives are unaffected.
  clear() {
    this.chunks = [];
  }

  get firstSequence(): number | null {
    return this.chunks.length ? this.chunks[0].firstSequence : null;
  }

  get lastSequence(): number | null {
    return this.chunks.length ? this.chunks[this.chunks.length - 1].lastSequence : null;
  }

  get size(): number {
    return this.chunks.reduce((total, chunk) => total + chunk.length, 0);
  }

  // The number of places where kept samples are missing.
  get gapCount(): number {
    let gaps = 0;
    for (let c = 1; c < this.chunks.length; c++) {
      if (this.chunks[c].firstSequence !== this.chunks[c - 1].lastSequence + 1) gaps++;
    }
    return gaps;
  }

  // Copy every series' value at sequence into out, indexed by series. Returns false if the sample is not kept.
  sampleAt(sequence: number, out: Float64Array): boolean {
    const chunk = this.chunkHolding(sequence);
    if (!chunk) return false;
    const i = sequence - chunk.firstSequence;
    for (let s = 0; s < SERIES_COUNT; s++) {
      out[s] = chunk.values[s * CHUNK_SIZE + i];
    }
    return true;
  }

  // Every series over sequences start .. end, at a resolution for a plot `pixels` wide: the samples themselves when
  // there are few enough, and otherwise the minimum and maximum of each block of samples, which keeps every peak.
  series(start: number, end: number, pixels: number): SeriesView {
    const x: number[] = [];
    const y = Array.from({ length: SERIES_COUNT }, () => [] as (number | null)[]);
    if (!(end > start)) return { x, y };

    const dt = this.samplePeriod;
    // One sample beyond each end, so lines run to the plot's edges.
    const first = Math.floor(start) - 1;
    const last = Math.ceil(end) + 1;
    const perPixel = (end - start) / Math.max(1, pixels);
    // Blocks of half to one pixel, so two to four points per pixel.
    const level = Math.min(CHUNK_BITS, Math.floor(Math.log2(Math.max(1, perPixel))));
    const extent: Extent = { lo: Infinity, hi: -Infinity };
    let previous: Chunk | undefined;

    for (const chunk of this.chunks) {
      if (chunk.lastSequence < first) continue;
      if (chunk.firstSequence > last) break;
      if (previous && chunk.firstSequence !== previous.lastSequence + 1) {
        x.push(((previous.lastSequence + chunk.firstSequence) / 2) * dt);
        for (const column of y) column.push(null);
      }
      previous = chunk;

      const a = Math.max(first, chunk.firstSequence) - chunk.firstSequence;
      const b = Math.min(last, chunk.lastSequence) - chunk.firstSequence;
      if (level < FIRST_LEVEL) {
        for (let i = a; i <= b; i++) {
          x.push((chunk.firstSequence + i) * dt);
          for (let s = 0; s < SERIES_COUNT; s++) {
            const value = chunk.values[s * CHUNK_SIZE + i];
            y[s].push(Number.isNaN(value) ? null : value);
          }
        }
      } else {
        for (let block = a >> level; block <= b >> level; block++) {
          // The blocks at the ends of the range count only their samples inside it, so a peak outside the range
          // never shows inside it.
          const from = Math.max(a, block << level);
          const to = Math.min(b, ((block + 1) << level) - 1);
          const whole = from === block << level && to === ((block + 1) << level) - 1;
          const span = to - from + 1;
          const base = chunk.firstSequence + from;
          // The minimum, then the maximum. Their real order within the block is not kept; at under a pixel per
          // block, it makes no visible difference.
          x.push((base + (span - 1) * 0.25) * dt, (base + (span - 1) * 0.75) * dt);
          for (let s = 0; s < SERIES_COUNT; s++) {
            extent.lo = Infinity;
            extent.hi = -Infinity;
            if (whole) chunk.widenByBlock(level, s, block, extent);
            else chunk.widenByRange(s, from, to, extent);
            const empty = extent.lo > extent.hi;
            y[s].push(empty ? null : extent.lo, empty ? null : extent.hi);
          }
        }
      }
    }
    return { x, y };
  }

  // The range of series s over sequences start .. end, or null if no value there is kept.
  extent(s: number, start: number, end: number): [number, number] | null {
    const extent: Extent = { lo: Infinity, hi: -Infinity };
    const first = Math.floor(start);
    const last = Math.ceil(end);
    for (const chunk of this.chunks) {
      if (chunk.lastSequence < first) continue;
      if (chunk.firstSequence > last) break;
      chunk.widenByRange(
        s,
        Math.max(first, chunk.firstSequence) - chunk.firstSequence,
        Math.min(last, chunk.lastSequence) - chunk.firstSequence,
        extent,
      );
    }
    return extent.lo > extent.hi ? null : [extent.lo, extent.hi];
  }

  // The XY path over sequences start .. end, leaving out each point within tolerance (in mm, on both axes) of the
  // last one kept. The last point is always kept, so the path ends where the tool is.
  path(start: number, end: number, tolerance: number): PathView {
    const view: PathView = { x: [], y: [], sequence: [] };
    const first = Math.floor(start);
    const last = Math.ceil(end);
    const xBase = seriesIndex(0, 0) * CHUNK_SIZE;
    const yBase = seriesIndex(0, 1) * CHUNK_SIZE;
    let previous: Chunk | undefined;
    let keptX = NaN;
    let keptY = NaN;

    for (const chunk of this.chunks) {
      if (chunk.lastSequence < first) continue;
      if (chunk.firstSequence > last) break;
      if (previous && chunk.firstSequence !== previous.lastSequence + 1) {
        view.x.push(null);
        view.y.push(null);
        view.sequence.push(NaN);
        keptX = NaN;
      }
      previous = chunk;

      const a = Math.max(first, chunk.firstSequence) - chunk.firstSequence;
      const b = Math.min(last, chunk.lastSequence) - chunk.firstSequence;
      const lastInView = chunk.lastSequence >= last || chunk === this.chunks[this.chunks.length - 1];
      for (let i = a; i <= b; i++) {
        const px = chunk.values[xBase + i];
        const py = chunk.values[yBase + i];
        if (
          Number.isNaN(keptX) ||
          Math.abs(px - keptX) > tolerance ||
          Math.abs(py - keptY) > tolerance ||
          (lastInView && i === b)
        ) {
          view.x.push(px);
          view.y.push(py);
          view.sequence.push(chunk.firstSequence + i);
          keptX = px;
          keptY = py;
        }
      }
    }
    return view;
  }

  private chunkHolding(sequence: number): Chunk | undefined {
    let lo = 0;
    let hi = this.chunks.length - 1;
    while (lo <= hi) {
      const mid = (lo + hi) >> 1;
      const chunk = this.chunks[mid];
      if (sequence < chunk.firstSequence) hi = mid - 1;
      else if (sequence > chunk.lastSequence) lo = mid + 1;
      else return chunk;
    }
    return undefined;
  }
}
