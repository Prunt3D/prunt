// Reads the simulator's samples incrementally: each request asks for the samples after the last one received, so
// every sample crosses the network once. See Plot_Samples_Content in prunt_simulator_samples.ads for the format.

import { AXIS_COUNT } from "./sample_store.js";

export interface SampleBatch {
  epoch: number;
  samplePeriod: number;
  firstSequence: number;
  count: number;
  // The newest sequence the simulator holds, which is newer than the batch's last sample if more are ready.
  newestSequence: number;
  // Positions in mm, one array per axis.
  positions: Float64Array[];
}

export type StreamState = { kind: "live" } | { kind: "held" } | { kind: "failed"; message: string };

const FORMAT_VERSION = 1;
const HEADER_BYTES = 40;
// How long to wait for new samples once caught up, and before retrying after a failed request.
const POLL_INTERVAL_MS = 150;
const RETRY_INTERVAL_MS = 1000;

export function decodeBatch(buffer: ArrayBuffer): SampleBatch {
  if (buffer.byteLength < HEADER_BYTES) {
    throw new Error(`Sample reply is ${buffer.byteLength} bytes, shorter than its header`);
  }
  const view = new DataView(buffer);
  const version = view.getUint32(0, true);
  if (version !== FORMAT_VERSION) {
    throw new Error(`Sample reply has format version ${version}, not ${FORMAT_VERSION}`);
  }

  const count = Number(view.getBigInt64(24, true));
  const expectedBytes = HEADER_BYTES + count * AXIS_COUNT * 8;
  if (buffer.byteLength !== expectedBytes) {
    throw new Error(`Sample reply is ${buffer.byteLength} bytes, not the ${expectedBytes} its header gives`);
  }

  const positions: Float64Array[] = [];
  for (let axis = 0; axis < AXIS_COUNT; axis++) {
    const column = new Float64Array(count);
    const base = HEADER_BYTES + axis * count * 8;
    for (let i = 0; i < count; i++) {
      column[i] = view.getFloat64(base + i * 8, true);
    }
    positions.push(column);
  }

  return {
    epoch: view.getUint32(4, true),
    samplePeriod: view.getFloat64(8, true),
    firstSequence: Number(view.getBigInt64(16, true)),
    count,
    newestSequence: Number(view.getBigInt64(32, true)),
    positions,
  };
}

function delay(ms: number): Promise<void> {
  return new Promise((resolve) => window.setTimeout(resolve, ms));
}

// Polls for new samples for as long as the page is open: at once while the simulator holds more than one reply's
// worth, and every POLL_INTERVAL_MS once caught up. While held, it reads nothing, and it then carries on from the last
// sample it read. If the simulator has dropped samples since, the next batch starts after a gap.
export class SampleStream {
  // Epoch 0 is never current, so the first request starts at the oldest sample held.
  private epoch = 0;
  private after = -1;
  private held = false;
  private resume: (() => void) | null = null;

  constructor(
    private readonly onBatch: (batch: SampleBatch) => void,
    private readonly onState: (state: StreamState) => void,
  ) {}

  hold(held: boolean) {
    this.held = held;
    if (!held) this.resume?.();
  }

  async run() {
    for (;;) {
      if (this.held) {
        this.onState({ kind: "held" });
        await new Promise<void>((resolve) => (this.resume = resolve));
        this.resume = null;
        continue;
      }

      let caughtUp = true;
      try {
        const response = await fetch(`/extras/samples/${this.epoch}/${this.after}.bin`, { cache: "no-store" });
        if (!response.ok) {
          throw new Error(`${response.status} ${response.statusText}`);
        }
        const batch = decodeBatch(await response.arrayBuffer());
        // A hold also covers the request already on its way when it began: its samples could push the held range out
        // of the store, so they are dropped here and read again once the plots follow.
        if (this.held) continue;
        if (batch.epoch !== this.epoch) {
          this.epoch = batch.epoch;
          this.after = -1;
        }
        if (batch.count > 0) {
          this.after = batch.firstSequence + batch.count - 1;
        }
        caughtUp = batch.newestSequence <= this.after;
        this.onState({ kind: "live" });
        this.onBatch(batch);
      } catch (error) {
        this.onState({ kind: "failed", message: error instanceof Error ? error.message : String(error) });
        await delay(RETRY_INTERVAL_MS);
        continue;
      }
      if (caughtUp) {
        await delay(POLL_INTERVAL_MS);
      }
    }
  }
}
