import uPlot from "./uPlot.esm.js";
import { AXES, AXIS_COUNT, ORDERS, PathView, SERIES_COUNT, SampleStore, seriesIndex } from "./sample_store.js";
import { SampleBatch, SampleStream, StreamState } from "./sample_stream.js";

// ---------- Settings ----------

// The simulator holds about 3.3 s of samples. The page keeps its own, for up to this long.
const RETENTION_S = 30;
const WINDOW_SPANS_S = [1, 3, 10, 30];
const DEFAULT_SPAN_S = 3;
const TIME_PLOT_HEIGHT = 200;
const PATH_PLOT_HEIGHT = 440;
// How close, in CSS pixels, the pointer must be to the path to pick a sample from it.
const PATH_HOVER_PX = 16;
const PLOT_FONT = '11px "B612 Mono", ui-monospace, monospace';
// As in the main interface's status charts, lines take theme tokens, read at draw time so plots follow the theme.
const AXIS_COLORS = ["--ink", "--rev", "--caution", "--ink-muted"];
const THEME_STORAGE_KEY = "prunt-theme";

// ---------- State ----------

// Following, the plots show the last `span` seconds of motion as it arrives. Otherwise they hold a fixed range, and
// the page reads no samples, so that what it shows stays kept for as long as it is looked at.
type TimeWindow = { follow: true; span: number } | { follow: false; start: number; end: number };

interface TimePlot {
  order: number;
  plot: uPlot;
  host: HTMLElement;
  values: HTMLElement[];
  keyItems: HTMLElement[];
}

type Range = [number, number];

const store = new SampleStore(RETENTION_S);
const stream = new SampleStream(onBatch, onStreamState);
let timeWindow: TimeWindow = { follow: true, span: DEFAULT_SPAN_S };
let followSpan = DEFAULT_SPAN_S;
// The time range the plots show, in seconds of motion.
let shownRange: Range = [0, DEFAULT_SPAN_S];
// The box the XY path was zoomed to, or null to fit the path. Either way, the shown box is widened to equal scales.
let pathZoom: { x: Range; y: Range } | null = null;
let pathRange: { x: Range; y: Range } = { x: [0, 1], y: [0, 1] };
let pathView: PathView = { x: [], y: [], sequence: [] };
const axisShown = AXES.map(() => true);
// The sample under the pointer, from whichever plot it is over.
let hover: { sequence: number; source: "time" | "path" } | null = null;
// The time plot under the pointer. Its cursor alone picks the sample: the others' cursors only follow it, and they also
// move whenever their data does.
let pointerPlot: uPlot | null = null;

const timePlots: TimePlot[] = [];
let pathPlot: uPlot;
let renderQueued = false;
let readoutQueued = false;
const readoutSample = new Float64Array(SERIES_COUNT);
const markerSample = new Float64Array(SERIES_COUNT);

// ---------- Elements ----------

function byId<T extends HTMLElement>(id: string): T {
  return document.getElementById(id) as T;
}

const streamStatus = byId<HTMLElement>("stream-status");
const sheet = byId<HTMLElement>("sim-sheet");
const windowSpans = byId<HTMLElement>("window-spans");
const axisToggles = byId<HTMLElement>("axis-toggles");
const followButton = byId<HTMLButtonElement>("btn-follow");
const clearButton = byId<HTMLButtonElement>("btn-clear");
const commandForm = byId<HTMLFormElement>("command-form");
const commandInput = byId<HTMLInputElement>("command-input");
const commandFeedback = byId<HTMLElement>("command-feedback");
const readoutTitle = byId<HTMLElement>("readout-title");
const readoutTime = byId<HTMLElement>("readout-time");
const readout = byId<HTMLElement>("readout");
const readoutSpeed = byId<HTMLElement>("readout-speed");
const readoutKept = byId<HTMLElement>("readout-kept");
const readoutGaps = byId<HTMLElement>("readout-gaps");
const pathHost = byId<HTMLElement>("path-plot");

function el<K extends keyof HTMLElementTagNameMap>(tag: K, className = "", text = ""): HTMLElementTagNameMap[K] {
  const node = document.createElement(tag);
  if (className) node.className = className;
  if (text) node.textContent = text;
  return node;
}

function setText(node: HTMLElement, text: string) {
  if (node.textContent !== text) node.textContent = text;
}

// A short line in an axis' colour, as in the status view's legends.
function swatch(axis: number): SVGSVGElement {
  const ns = "http://www.w3.org/2000/svg";
  const svg = document.createElementNS(ns, "svg");
  svg.setAttribute("class", "st-swatch");
  svg.setAttribute("viewBox", "0 0 22 6");
  svg.setAttribute("aria-hidden", "true");
  const line = document.createElementNS(ns, "line");
  line.setAttribute("x1", "0");
  line.setAttribute("y1", "3");
  line.setAttribute("x2", "22");
  line.setAttribute("y2", "3");
  line.style.stroke = `var(${AXIS_COLORS[axis]})`;
  svg.appendChild(line);
  return svg;
}

// ---------- Theme ----------

// The main interface keeps its theme choice in local storage. Follow it, and follow changes made in its tabs.
function storedTheme(): string {
  try {
    return localStorage.getItem(THEME_STORAGE_KEY) || "auto";
  } catch {
    return "auto";
  }
}

function applyTheme() {
  const theme = storedTheme();
  const light = window.matchMedia("(prefers-color-scheme: light)").matches;
  document.documentElement.setAttribute("data-theme", theme === "auto" ? (light ? "light" : "dark") : theme);
}

function themeColor(token: string): string {
  return getComputedStyle(document.documentElement).getPropertyValue(token).trim();
}

// ---------- Formatting ----------

// Five significant digits, switching to exponents for derivatives of fine motion, whose values run to 1e12 and more.
function formatQuantity(value: number): string {
  if (!Number.isFinite(value)) return "—";
  const magnitude = Math.abs(value);
  if (magnitude === 0) return "0";
  if (magnitude >= 1e6 || magnitude < 1e-3) return value.toExponential(3).replace("e+", "e");
  return value.toPrecision(5);
}

function formatFixed(value: number, decimals: number): string {
  if (!Number.isFinite(value)) return "—";
  if (Math.abs(value) < 0.5 * 10 ** -decimals) value = 0; // Never show -0.000.
  return value.toFixed(decimals);
}

// The fewest decimals that write step exactly, such as 1 for 2.5.
function decimalsOf(step: number): number {
  for (let decimals = 0; decimals < 12; decimals++) {
    const scaled = step * 10 ** decimals;
    if (Math.abs(scaled - Math.round(scaled)) <= scaled * 1e-6) return decimals;
  }
  return 12;
}

// Tick labels with as many digits as the tick step needs.
function formatTicks(_self: uPlot, splits: number[]): string[] {
  if (splits.length === 0) return [];
  const step = splits.length > 1 ? Math.abs(splits[1] - splits[0]) : Math.abs(splits[0]) || 1;
  const largest = Math.max(...splits.map(Math.abs));
  if (largest >= 1e5) {
    const digits = Math.min(6, decimalsOf(step / 10 ** Math.floor(Math.log10(largest))));
    return splits.map((v) => (Math.abs(v) < step * 1e-6 ? "0" : v.toExponential(digits).replace("e+", "e")));
  }
  return splits.map((v) => formatFixed(v, decimalsOf(step)));
}

// Room for the longest tick label; B612 Mono at 11 px is about 7 px a character.
function axisSize(_self: uPlot, values: string[] | null): number {
  const longest = values ? Math.max(0, ...values.map((value) => value.length)) : 4;
  return 18 + longest * 7;
}

// The y-axis width each time plot's labels need. They all take the widest, so their time axes line up.
const wantedAxisWidths = new Map<uPlot, number>();
let sharedAxisWidth = 0;

function timeAxisSize(self: uPlot, values: string[] | null): number {
  const wanted = axisSize(self, values);
  wantedAxisWidths.set(self, wanted);
  return Math.max(wanted, sharedAxisWidth);
}

function alignTimeAxes() {
  const widest = Math.max(0, ...wantedAxisWidths.values());
  if (widest === sharedAxisWidth) return;
  sharedAxisWidth = widest;
  for (const { plot } of timePlots) plot.batch(() => plot.redraw(false, true));
}

// ---------- Plots ----------

function axisStyle(): uPlot.Axis {
  return {
    font: PLOT_FONT,
    stroke: () => themeColor("--ink-muted"),
    ticks: { stroke: () => themeColor("--ink"), width: 1, size: 5 },
    grid: { stroke: () => themeColor("--construction"), width: 0.8, dash: [3, 3] },
    values: formatTicks,
  };
}

function paddedRange(_self: uPlot, min: number | null, max: number | null): Range {
  if (min === null || max === null || !Number.isFinite(min) || !Number.isFinite(max)) return [-1, 1];
  if (min === max) {
    const pad = Math.max(Math.abs(min) * 0.05, 1);
    return [min - pad, max + pad];
  }
  const pad = (max - min) * 0.06;
  return [min - pad, max + pad];
}

function plotWidth(host: HTMLElement): number {
  return Math.max(1, Math.floor(host.clientWidth));
}

// The plotting area's width in CSS pixels.
function plotAreaWidth(plot: uPlot): number {
  return plot.bbox.width / uPlot.pxRatio;
}

function clearSelection(plot: uPlot) {
  plot.setSelect({ left: 0, top: 0, width: 0, height: 0 }, false);
}

function makeTimePlot(host: HTMLElement): uPlot {
  const opts: uPlot.Options = {
    width: plotWidth(host),
    height: TIME_PLOT_HEIGHT,
    legend: { show: false },
    cursor: {
      y: false,
      points: { show: false },
      sync: { key: "sim-time", setSeries: false },
      // A drag picks the time range, which this page applies to every plot itself.
      drag: { x: true, y: false, setScale: false },
      bind: { dblclick: () => null },
    },
    scales: {
      x: { time: false, range: () => shownRange },
      y: { range: paddedRange },
    },
    series: [
      {},
      ...AXES.map((_axis, axis) => ({
        stroke: () => themeColor(AXIS_COLORS[axis]),
        width: 1.25,
        show: axisShown[axis],
        points: { show: false },
      })),
    ],
    axes: [
      { ...axisStyle(), size: 30 },
      { ...axisStyle(), size: timeAxisSize },
    ],
    hooks: {
      setSelect: [
        (self: uPlot) => {
          const { left, width } = self.select;
          clearSelection(self);
          // A click also ends in a selection, of no width.
          if (width < 3) return;
          setTimeWindow({ follow: false, start: self.posToVal(left, "x"), end: self.posToVal(left + width, "x") });
        },
      ],
      setCursor: [(self: uPlot) => onTimeCursor(self)],
    },
  };
  const plot = new uPlot(opts, [[], ...AXES.map(() => [])], host);
  plot.over.addEventListener("dblclick", () => setTimeWindow({ follow: true, span: followSpan }));
  plot.over.addEventListener("mouseenter", () => (pointerPlot = plot));
  plot.over.addEventListener("mouseleave", () => {
    if (pointerPlot === plot) pointerPlot = null;
    if (hover?.source === "time") {
      hover = null;
      requestReadout();
    }
  });
  return plot;
}

// The path, through the points of pathView, broken at nulls. uPlot's own line paths assume X is sorted.
function pathBuilder(self: uPlot, seriesIdx: number): uPlot.Series.Paths | null {
  const [xs, ys] = self.data[seriesIdx] as unknown as [(number | null)[], (number | null)[]];
  const path = new Path2D();
  let drawing = false;
  for (let i = 0; i < xs.length; i++) {
    const x = xs[i];
    const y = ys[i];
    if (x === null || y === null) {
      drawing = false;
      continue;
    }
    const px = self.valToPos(x, "x", true);
    const py = self.valToPos(y, "y", true);
    if (drawing) {
      path.lineTo(px, py);
    } else {
      path.moveTo(px, py);
      drawing = true;
    }
  }
  return { stroke: path, fill: null, clip: null, flags: 0 };
}

function makePathPlot(host: HTMLElement): uPlot {
  const opts: uPlot.Options = {
    mode: 2,
    width: plotWidth(host),
    height: PATH_PLOT_HEIGHT,
    legend: { show: false },
    cursor: {
      points: { show: false },
      drag: { x: true, y: true, setScale: false },
      bind: { dblclick: () => null },
    },
    // Set by renderPath, to keep the scales equal.
    scales: {
      x: { time: false, auto: false },
      y: { auto: false },
    },
    series: [
      {},
      { stroke: () => themeColor("--ink"), width: 1.25, paths: pathBuilder, points: { show: false } },
    ],
    axes: [
      { ...axisStyle(), size: 30 },
      { ...axisStyle(), size: axisSize },
    ],
    hooks: {
      setSelect: [
        (self: uPlot) => {
          const { left, top, width, height } = self.select;
          clearSelection(self);
          if (width < 3 || height < 3) return;
          const x0 = self.posToVal(left, "x");
          const x1 = self.posToVal(left + width, "x");
          const y0 = self.posToVal(top + height, "y");
          const y1 = self.posToVal(top, "y");
          pathZoom = { x: [x0, x1], y: [y0, y1] };
          requestRender();
        },
      ],
      setCursor: [(self: uPlot) => onPathCursor(self)],
      draw: [() => placePathMarkers()],
    },
  };
  const plot = new uPlot(opts, [null, [[], []]] as unknown as uPlot.AlignedData, host);
  plot.over.addEventListener("dblclick", () => {
    pathZoom = null;
    requestRender();
  });
  return plot;
}

const toolMarker = el("div", "sim-marker sim-marker-tool");
const hoverMarker = el("div", "sim-marker sim-marker-hover");

function placeMarker(marker: HTMLElement, x: number | null, y: number | null) {
  if (x === null || y === null || !Number.isFinite(x) || !Number.isFinite(y)) {
    marker.hidden = true;
    return;
  }
  const left = pathPlot.valToPos(x, "x");
  const top = pathPlot.valToPos(y, "y");
  const height = pathPlot.bbox.height / uPlot.pxRatio;
  marker.hidden = !(left >= 0 && top >= 0 && left <= plotAreaWidth(pathPlot) && top <= height);
  marker.style.transform = `translate(${left}px, ${top}px)`;
}

function placePathMarkers() {
  const last = pathView.x.length - 1;
  placeMarker(toolMarker, last >= 0 ? pathView.x[last] : null, last >= 0 ? pathView.y[last] : null);
  const hovered = hover !== null && store.sampleAt(hover.sequence, markerSample);
  placeMarker(hoverMarker, hovered ? markerSample[0] : null, hovered ? markerSample[1] : null);
}

// ---------- Hover ----------

function onTimeCursor(self: uPlot) {
  if (self !== pointerPlot) return;
  const left = self.cursor.left ?? -1;
  const dt = store.samplePeriod;
  hover = left >= 0 && dt > 0 ? { sequence: Math.round(self.posToVal(left, "x") / dt), source: "time" } : null;
  requestReadout();
}

// Show the sample hovered on the path on the time plots too. Their hooks ignore it, since no pointer is over them.
function placeTimeCursors() {
  const t = hover ? hover.sequence * store.samplePeriod : NaN;
  for (const { plot } of timePlots) {
    plot.setCursor({ left: hover ? plot.valToPos(t, "x") : -10, top: -10 }, false);
  }
}

function onPathCursor(self: uPlot) {
  const left = self.cursor.left ?? -1;
  const top = self.cursor.top ?? -1;
  let sequence: number | null = null;
  if (left >= 0 && top >= 0 && pathView.x.length > 0) {
    // Nearest kept point of the path, in mm. The scales are equal, so one threshold serves both axes.
    const x = self.posToVal(left, "x");
    const y = self.posToVal(top, "y");
    const mmPerPixel = (pathRange.x[1] - pathRange.x[0]) / plotAreaWidth(self);
    let best = (PATH_HOVER_PX * mmPerPixel) ** 2;
    for (let i = 0; i < pathView.x.length; i++) {
      const px = pathView.x[i];
      const py = pathView.y[i];
      if (px === null || py === null) continue;
      const distance = (px - x) ** 2 + (py - y) ** 2;
      if (distance <= best) {
        best = distance;
        sequence = pathView.sequence[i];
      }
    }
  }

  if (sequence !== null) {
    hover = { sequence, source: "path" };
  } else if (hover?.source === "path") {
    hover = null;
  } else {
    return;
  }
  placeTimeCursors();
  requestReadout();
}

// ---------- Rendering ----------

function requestRender() {
  if (renderQueued) return;
  renderQueued = true;
  window.requestAnimationFrame(render);
}

function requestReadout() {
  if (readoutQueued) return;
  readoutQueued = true;
  window.requestAnimationFrame(() => {
    readoutQueued = false;
    updateReadout();
    placePathMarkers();
  });
}

function currentRange(): Range {
  if (!timeWindow.follow) return [timeWindow.start, timeWindow.end];
  const dt = store.samplePeriod;
  const first = store.firstSequence;
  const last = store.lastSequence;
  if (first === null || last === null) return [shownRange[1] - timeWindow.span, shownRange[1]];
  const end = last * dt;
  const start = Math.max(first * dt, end - timeWindow.span);
  return end > start ? [start, end] : [end - timeWindow.span, end];
}

function render() {
  renderQueued = false;
  shownRange = currentRange();
  const dt = store.samplePeriod;
  const [start, end] = dt > 0 ? [shownRange[0] / dt, shownRange[1] / dt] : [0, 0];

  const pixels = Math.max(1, ...timePlots.map(({ plot }) => plotAreaWidth(plot)));
  const series = store.series(start, end, pixels);
  // uPlot otherwise applies new data in a microtask, and the axis widths and scales read below would be the old ones.
  for (const { order, plot } of timePlots) {
    const values = series.y.slice(seriesIndex(order, 0), seriesIndex(order, AXIS_COUNT));
    plot.batch(() => plot.setData([series.x, ...values]));
  }
  alignTimeAxes();
  // A new time range moves the hovered time across the plots.
  if (hover?.source === "path") placeTimeCursors();
  renderPath(start, end);
  updateReadout();
  updateKept();
}

function renderPath(start: number, end: number) {
  const width = Math.max(1, pathPlot.bbox.width);
  const height = Math.max(1, pathPlot.bbox.height);
  let box = pathZoom;
  if (!box) {
    const xExtent = store.extent(seriesIndex(0, 0), start, end);
    const yExtent = store.extent(seriesIndex(0, 1), start, end);
    if (xExtent && yExtent) {
      const pad = Math.max(xExtent[1] - xExtent[0], yExtent[1] - yExtent[0]) * 0.05 || 1;
      box = { x: [xExtent[0] - pad, xExtent[1] + pad], y: [yExtent[0] - pad, yExtent[1] + pad] };
    } else {
      box = { x: [0, 1], y: [0, 1] };
    }
  }
  // Equal scales, so the path keeps its shape: widen the box on whichever axis has room to spare.
  const scale = Math.max((box.x[1] - box.x[0]) / width, (box.y[1] - box.y[0]) / height);
  const xMid = (box.x[0] + box.x[1]) / 2;
  const yMid = (box.y[0] + box.y[1]) / 2;
  pathRange = {
    x: [xMid - (scale * width) / 2, xMid + (scale * width) / 2],
    y: [yMid - (scale * height) / 2, yMid + (scale * height) / 2],
  };
  // Points closer than a device pixel to the last one drawn add nothing to the line.
  pathView = store.path(start, end, scale);
  pathPlot.batch(() => {
    pathPlot.setData([null, [pathView.x, pathView.y]] as unknown as uPlot.AlignedData, false);
    pathPlot.setScale("x", { min: pathRange.x[0], max: pathRange.x[1] });
    pathPlot.setScale("y", { min: pathRange.y[0], max: pathRange.y[1] });
  });
}

const droValues: HTMLElement[] = [];
const droRates: HTMLElement[] = [];

function buildReadout() {
  for (const axis of AXES) {
    const cell = el("div", "st-axis");
    const value = el("div", "st-axis-value", "—");
    const rate = el("div", "st-axis-offset", "—");
    cell.append(el("div", "st-axis-name", axis), value, rate);
    readout.appendChild(cell);
    droValues.push(value);
    droRates.push(rate);
  }
}

function updateReadout() {
  const sequence = hover?.sequence ?? store.lastSequence;
  const found = sequence !== null && store.sampleAt(sequence, readoutSample);
  if (!found) readoutSample.fill(NaN);

  setText(readoutTitle, hover ? "At pointer" : "Latest sample");
  setText(readoutTime, found ? `t ${formatFixed(sequence * store.samplePeriod, 5)} s` : "");
  for (let axis = 0; axis < AXIS_COUNT; axis++) {
    setText(droValues[axis], formatFixed(readoutSample[seriesIndex(0, axis)], 3));
    setText(droRates[axis], `${formatQuantity(readoutSample[seriesIndex(1, axis)])} mm/s`);
  }
  const vx = readoutSample[seriesIndex(1, 0)];
  const vy = readoutSample[seriesIndex(1, 1)];
  const vz = readoutSample[seriesIndex(1, 2)];
  setText(readoutSpeed, `${formatQuantity(Math.hypot(vx, vy, vz))} mm/s`);

  for (const { order, values } of timePlots) {
    for (let axis = 0; axis < AXIS_COUNT; axis++) {
      setText(values[axis], formatQuantity(readoutSample[seriesIndex(order, axis)]));
    }
  }
}

function updateKept() {
  const first = store.firstSequence;
  const last = store.lastSequence;
  const seconds = first === null || last === null ? 0 : (last - first + 1) * store.samplePeriod;
  setText(readoutKept, `${store.size.toLocaleString()} samples, ${formatFixed(seconds, 2)} s`);
  const gaps = store.gapCount;
  readoutGaps.hidden = gaps === 0;
  setText(
    readoutGaps,
    `Samples are missing in ${gaps === 1 ? "one place" : `${gaps} places`}: the simulator keeps only the last few ` +
      "seconds of them, and these were not read in time, or not read while the plots were held.",
  );
}

// ---------- Controls ----------

function setTimeWindow(next: TimeWindow) {
  timeWindow = next;
  if (next.follow) followSpan = next.span;
  stream.hold(!next.follow);
  for (const button of windowSpans.querySelectorAll("button")) {
    button.setAttribute("aria-pressed", String(next.follow && Number(button.dataset.span) === next.span));
  }
  followButton.setAttribute("aria-pressed", String(next.follow));
  requestRender();
}

function buildControls() {
  for (const span of WINDOW_SPANS_S) {
    const button = el("button", "", `${span} s`);
    button.type = "button";
    button.dataset.span = String(span);
    button.title = `Follow the last ${span} s of motion`;
    button.addEventListener("click", () => setTimeWindow({ follow: true, span }));
    windowSpans.appendChild(button);
  }

  AXES.forEach((name, axis) => {
    const button = el("button", "", name);
    button.type = "button";
    button.setAttribute("aria-pressed", "true");
    button.title = `Show ${name} on the time plots`;
    button.addEventListener("click", () => {
      axisShown[axis] = !axisShown[axis];
      button.setAttribute("aria-pressed", String(axisShown[axis]));
      for (const { plot, keyItems } of timePlots) {
        plot.setSeries(axis + 1, { show: axisShown[axis] });
        keyItems[axis].classList.toggle("off", !axisShown[axis]);
      }
      requestRender();
    });
    axisToggles.appendChild(button);
  });

  followButton.addEventListener("click", () => {
    setTimeWindow(
      timeWindow.follow
        ? { follow: false, start: shownRange[0], end: shownRange[1] }
        : { follow: true, span: followSpan },
    );
  });

  clearButton.addEventListener("click", () => {
    store.clear();
    hover = null;
    pathZoom = null;
    setTimeWindow({ follow: true, span: followSpan });
  });

  setTimeWindow(timeWindow);
}

function buildTimePlots() {
  ORDERS.forEach(({ title, unit }, order) => {
    const cell = el("section", "st-cell");
    const head = el("div", "st-cell-head");
    head.appendChild(el("h3", "st-label", `${title} · ${unit}`));
    if (order === 0) head.appendChild(el("span", "sim-hint", "Drag to zoom · double-click to follow"));
    const host = el("div", "sim-plot-host");
    const key = el("div", "sim-key");
    const values: HTMLElement[] = [];
    const keyItems: HTMLElement[] = [];
    AXES.forEach((name, axis) => {
      const item = el("span", "sim-key-item");
      const value = el("b", "", "—");
      item.append(swatch(axis), el("span", "", name), value);
      key.appendChild(item);
      values.push(value);
      keyItems.push(item);
    });
    cell.append(head, host, key);
    sheet.appendChild(cell);
    timePlots.push({ order, plot: makeTimePlot(host), host, values, keyItems });
  });
}

function showFeedback(text: string, tone: "pending" | "done" | "fault") {
  commandFeedback.hidden = false;
  commandFeedback.dataset.tone = tone;
  setText(commandFeedback, text);
}

// The reply to a command shows under the form rather than anywhere that new samples rewrite. A command is rejected
// while a file is running, which is exactly when samples keep arriving.
async function sendCommand(command: string) {
  const submit = commandForm.querySelector<HTMLButtonElement>("button")!;
  submit.disabled = true;
  showFeedback(`Sending ${command}`, "pending");
  try {
    const response = await fetch("/run-command", { method: "POST", body: command });
    // The simulator only replies with success once it has queued the command, so losing the body after that must not
    // make the command look unsent, as sending it again would run it twice.
    const text = (await response.text().catch(() => "")).trim();
    if (!response.ok) {
      showFeedback(`Rejected ${command}: ${text || `${response.status} ${response.statusText}`}`, "fault");
      return;
    }
    let id: string | undefined;
    try {
      id = (JSON.parse(text) as { ID?: string }).ID;
    } catch {
      id = undefined;
    }
    showFeedback(id === undefined ? `Accepted ${command}` : `Accepted ${command} as command ${id}`, "done");
  } catch (error) {
    showFeedback(`Could not send ${command}: ${error instanceof Error ? error.message : String(error)}`, "fault");
  } finally {
    submit.disabled = false;
  }
}

// ---------- Stream ----------

function onBatch(batch: SampleBatch) {
  if (store.append(batch.epoch, batch.samplePeriod, batch.firstSequence, batch.positions, batch.count)) {
    // The simulator reset, and sequences restarted: a fixed time range or a hovered sample no longer means anything.
    hover = null;
    pathZoom = null;
    if (!timeWindow.follow) setTimeWindow({ follow: true, span: followSpan });
  }
  requestRender();
}

function onStreamState(state: StreamState) {
  streamStatus.classList.toggle("connected", state.kind === "live");
  streamStatus.classList.toggle("disconnected", state.kind === "failed");
  setText(streamStatus, { live: "Live", held: "Held", failed: "Disconnected" }[state.kind]);
  streamStatus.title = {
    live: "Reading samples from the simulator",
    held: "Not reading samples while a fixed time range is shown. Follow to read them again.",
    failed: state.kind === "failed" ? state.message : "",
  }[state.kind];
}

// ---------- Start ----------

applyTheme();
window.addEventListener("storage", (event) => {
  if (event.key === THEME_STORAGE_KEY || event.key === null) applyTheme();
});
window.matchMedia("(prefers-color-scheme: light)").addEventListener("change", applyTheme);
new MutationObserver(() => {
  for (const { plot } of timePlots) plot.redraw(false);
  pathPlot.redraw(false);
}).observe(document.documentElement, { attributes: true, attributeFilter: ["data-theme"] });

buildReadout();
pathPlot = makePathPlot(pathHost);
pathPlot.over.append(toolMarker, hoverMarker);
buildTimePlots();
buildControls();

commandForm.addEventListener("submit", (event) => {
  event.preventDefault();
  const command = commandInput.value.trim();
  if (command) void sendCommand(command);
});

const resizeObserver = new ResizeObserver((entries) => {
  for (const entry of entries) {
    const width = Math.floor(entry.contentRect.width);
    if (width <= 0) continue;
    const target = entry.target as HTMLElement;
    const plot = target === pathHost ? pathPlot : timePlots.find((p) => p.host === target)?.plot;
    if (plot && plot.width !== width) {
      plot.setSize({ width, height: plot === pathPlot ? PATH_PLOT_HEIGHT : TIME_PLOT_HEIGHT });
      requestRender();
    }
  }
});
resizeObserver.observe(pathHost);
for (const { host } of timePlots) resizeObserver.observe(host);

updateReadout();
updateKept();
void stream.run();
