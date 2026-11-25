import uPlot from './uPlot.esm.js';
import {
    answerWizard,
    cancelWizard,
    dismissWizard,
    getWizardList,
    getWizardState,
    startWizard,
    WizardDeclaration,
    WizardState,
    WizardStep,
    WizardWidget,
    wizardIsActive,
} from './api.js';
import { renderDescription } from './description_markup.js';
import { onLocaleChange, t } from './localization.js';
import { activateView } from './navigation.js';
import { wsClient } from './ws.js';

// The Setup page lists the setup wizards that the running modules offer and draws the active or last run. The server
// holds the run, so every tab draws the same step and any tab may answer it. Steps are drawn only from the widget
// vocabulary in api.ts; nothing here knows about a particular wizard.

let wizards: WizardDeclaration[] = [];
let state: WizardState | null = null;
// The step that an answer was sent for. Its controls stay disabled until the server shows another step.
let answeredSequence: string | null = null;
let feedback = '';
// Why the server refused the last Start, shown on that wizard's card, as there may be no run to show it with.
let startFailure: { wizard: string; message: string } | null = null;
// Parameter values chosen on the page, by wizard and parameter, kept across redraws.
const chosenParameters = new Map<string, Record<string, string>>();
// The wizard whose card a configuration link asked to show.
let highlightedWizard: string | null = null;
// The jog step size chosen for each jog widget, by widget ID.
const jogSteps = new Map<string, number>();
// The input controls of the step on show, by widget. Redraws, such as after a reconnection, a change of language or a
// failed answer, put the same controls back, so that what the user has entered but not sent stays, even a number that
// the browser cannot read yet, until the server shows another step.
type StepControl = HTMLInputElement | HTMLSelectElement;
let stepControls: { run: string; sequence: string; controls: Map<string, StepControl> } | null = null;
const PLOT_HEIGHT = 260;
const plots: { plot: uPlot; host: HTMLElement }[] = [];
// Plots follow the width of their host, which is 0 while the Setup page is hidden, so they are sized when it is shown.
const plotResizeObserver = new ResizeObserver(entries => {
    for (const entry of entries) {
        const width = Math.floor(entry.contentRect.width);
        const plot = plots.find(p => p.host === entry.target)?.plot;
        if (plot && width > 0 && plot.width !== width) plot.setSize({ width, height: PLOT_HEIGHT });
    }
});
const listeners = new Set<() => void>();
// The wizard updates received from the WebSocket and the refreshes started, so that a refresh can tell whether a
// newer update or a newer refresh overtook it.
let wizardUpdates = 0;
let refreshes = 0;
// The Wizard_List_Revision of the last status message. The server changes it whenever the modules that offer wizards
// are loaded or cleared, such as when the runtime starts, which can happen after this page fetched the list.
let wizardListRevision: number | null = null;
// The revision when the latest refresh started. The list it fetches is at least that new. Until it succeeds it is in
// flight or waiting to be retried, so a status message with this revision needs no refresh of its own.
let refreshRevision: number | null = null;
// A refresh that fails is retried after a delay that doubles with each failure in a row, up to the maximum. Otherwise
// one failed request at startup or during a module reload would leave the list stale until the connection drops.
const RETRY_MIN_MS = 1000;
const RETRY_MAX_MS = 30000;
let retryDelay = RETRY_MIN_MS;
let retryTimer: number | undefined;

function applyState(next: WizardState) {
    state = next;
    if (wizardIsActive(state)) startFailure = null;
    if (answeredSequence !== null && state.Sequence !== answeredSequence) answeredSequence = null;
}

export function initSetupView() {
    wsClient.on('wizard', (message: WizardState) => {
        wizardUpdates++;
        applyState(message);
        render();
    });
    wsClient.on('connected', () => {
        void refresh();
    });
    wsClient.on('tick', (message: any) => {
        const revision = message?.Wizard_List_Revision;
        if (typeof revision !== 'number') return;
        wizardListRevision = revision;
        if (revision !== refreshRevision) void refresh();
    });
    onLocaleChange(render);
    document.getElementById('btn-wizard-banner-open')?.addEventListener('click', () => activateView('setup-view'));
    document.getElementById('btn-wizard-banner-cancel')?.addEventListener('click', () => void cancelRun());
    void refresh();
}

/** Call Listener whenever the wizard list has been fetched again. */
export function onWizardsChanged(listener: () => void) {
    listeners.add(listener);
}

/** The wizards offered by the running modules, as last fetched. */
export function currentWizards(): WizardDeclaration[] {
    return wizards;
}

function normalizeConfigPath(path: string[]): string[] {
    const tail = path.length >= 3 && path[0] === 'Config' && path[2] === 'Config' ? [path[1], ...path.slice(3)] : path;
    // Variant records add these segments around their options on the configuration page.
    return tail.filter(segment => segment !== 'Kind' && segment !== 'Children');
}

/** Return the wizards that set the configuration field at Path, each with the parameters that the path implies. */
export function wizardLinksFor(path: string[]): { wizard: WizardDeclaration; parameters: Record<string, string> }[] {
    const field = normalizeConfigPath(path);
    const result: { wizard: WizardDeclaration; parameters: Record<string, string> }[] = [];
    for (const wizard of wizards) {
        for (const link of wizard.Config_Links) {
            const pattern = normalizeConfigPath(link);
            if (pattern.length !== field.length) continue;
            const parameters: Record<string, string> = {};
            const matches = pattern.every((segment, index) => {
                const capture = /^\{(.+)\}$/.exec(segment);
                if (capture) {
                    parameters[capture[1]] = field[index];
                    return true;
                }
                return segment === field[index];
            });
            // A field whose captured value the wizard does not offer, such as an axis it cannot calibrate, gets no link.
            const offered = Object.entries(parameters).every(([name, value]) =>
                wizard.Parameters.some(parameter => parameter.Name === name && parameter.Options.includes(value)));
            if (matches && offered) result.push({ wizard, parameters });
        }
    }
    return result;
}

/** Show the Setup page with Wizard's card chosen and its parameters set to Parameters. */
export function showWizard(wizard: string, parameters: Record<string, string>) {
    chosenParameters.set(wizard, { ...(chosenParameters.get(wizard) ?? {}), ...parameters });
    highlightedWizard = wizard;
    activateView('setup-view');
    render();
    document.querySelector<HTMLElement>(`[data-wizard-card='${CSS.escape(wizard)}']`)
        ?.scrollIntoView({ behavior: 'smooth', block: 'center' });
}

/** Fetch the list and the run again. IsRetry is set when a failed refresh is retried, which keeps its backoff. */
async function refresh(isRetry = false) {
    window.clearTimeout(retryTimer);
    retryTimer = undefined;
    if (!isRetry) retryDelay = RETRY_MIN_MS;
    const request = ++refreshes;
    const updatesBefore = wizardUpdates;
    refreshRevision = wizardListRevision;
    try {
        const [list, run] = await Promise.all([getWizardList(), getWizardState()]);
        if (request !== refreshes) return;
        wizards = list;
        // The server sends every change of the run over the WebSocket, so an update that arrived during the requests
        // is newer than the state they fetched, or will be followed by one that is.
        if (wizardUpdates === updatesBefore) applyState(run);
    } catch (error) {
        console.error(error);
        if (request !== refreshes) return;
        retryTimer = window.setTimeout(() => void refresh(true), retryDelay);
        retryDelay = Math.min(2 * retryDelay, RETRY_MAX_MS);
    }
    render();
    listeners.forEach(listener => listener());
}

function el<K extends keyof HTMLElementTagNameMap>(tag: K, className = '', text?: string): HTMLElementTagNameMap[K] {
    const node = document.createElement(tag);
    if (className) node.className = className;
    if (text !== undefined) node.textContent = text;
    return node;
}

function button(text: string, className: string, onClick: () => void, disabled = false): HTMLButtonElement {
    const node = el('button', className, text);
    node.type = 'button';
    node.disabled = disabled;
    node.addEventListener('click', onClick);
    return node;
}

function wizardKey(...parts: string[]): string {
    return ['wizard', ...parts].map(part => part.replace(/[^A-Za-z0-9_]+/g, '_')).join('.');
}

function stepText(step: WizardStep, field: 'title' | 'text', fallback: string): string {
    if (!state || !fallback) return fallback;
    return t(wizardKey(state.Wizard, 'step', step.ID, field), fallback);
}

function formatNumber(value: number | null, unit = ''): string {
    if (value === null || !Number.isFinite(value)) return '—';
    const text = Math.abs(value) >= 1000 || Number.isInteger(value) ? String(value) : String(Number(value.toPrecision(4)));
    return unit ? `${text} ${unit}` : text;
}

function render() {
    plotResizeObserver.disconnect();
    for (const { plot } of plots.splice(0)) plot.destroy();
    renderBanner();
    const view = document.getElementById('setup-content');
    if (view) {
        const focused = document.activeElement;
        view.replaceChildren();
        if (state && state.Phase !== 'NO_RUN') view.appendChild(renderRun(state));
        view.appendChild(renderList());
        // A step control that was put back lost the focus while it was out of the page.
        if (focused instanceof HTMLElement && focused !== document.activeElement && view.contains(focused)) {
            focused.focus({ preventScroll: true });
        }
    }
}

function renderBanner() {
    const banner = document.getElementById('wizard-banner');
    const title = document.getElementById('wizard-banner-title');
    if (!banner || !title) return;
    banner.hidden = !wizardIsActive(state);
    if (state && wizardIsActive(state)) {
        title.textContent = t('ui.setup.bannerRunning', 'Setup wizard running: {title}', { title: wizardTitle(state.Wizard, state.Title) });
    }
}

function wizardTitle(id: string, fallback: string): string {
    return t(wizardKey(id, 'title'), fallback);
}

function renderList(): HTMLElement {
    const section = el('section', 'setup-list');
    section.appendChild(el('h3', '', t('ui.setup.available', 'Available wizards')));
    if (!wizards.length) {
        section.appendChild(el('p', 'description', t('ui.setup.none', 'No setup wizards are available.')));
        return section;
    }

    const busy = wizardIsActive(state);
    for (const wizard of wizards) {
        const card = el('article', 'setup-card');
        card.dataset.wizardCard = wizard.ID;
        if (wizard.ID === highlightedWizard) card.classList.add('link-target-highlight');
        card.appendChild(el('h4', '', wizardTitle(wizard.ID, wizard.Title)));
        renderDescription(card, t(wizardKey(wizard.ID, 'description'), wizard.Description));

        const parameters = chosenParameters.get(wizard.ID) ?? {};
        for (const parameter of wizard.Parameters) {
            if (!parameter.Options.includes(parameters[parameter.Name] ?? '')) {
                parameters[parameter.Name] = parameter.Options[0] ?? '';
            }
            const label = el('label', 'setup-parameter');
            label.appendChild(el('span', 'st-label', t(wizardKey(wizard.ID, 'parameter', parameter.Name), parameter.Label)));
            const select = el('select');
            for (const option of parameter.Options) {
                const node = el('option', '', option);
                node.value = option;
                select.appendChild(node);
            }
            select.value = parameters[parameter.Name];
            select.addEventListener('change', () => {
                parameters[parameter.Name] = select.value;
            });
            label.appendChild(select);
            card.appendChild(label);
        }
        chosenParameters.set(wizard.ID, parameters);

        if (!wizard.Available) {
            card.appendChild(el('p', 'setup-reason', wizard.Unavailable_Reason));
        }
        if (startFailure?.wizard === wizard.ID) card.appendChild(el('p', 'setup-reason', startFailure.message));
        const start = button(t('ui.setup.start', 'Start'), 'btn btn-primary', () => void start_(wizard.ID), busy || !wizard.Available);
        if (busy) start.title = t('ui.setup.busy', 'Another setup wizard is already running.');
        card.appendChild(start);
        section.appendChild(card);
    }
    return section;
}

async function start_(wizard: string) {
    feedback = '';
    startFailure = null;
    highlightedWizard = null;
    try {
        await startWizard(wizard, chosenParameters.get(wizard) ?? {});
    } catch (error) {
        startFailure = { wizard, message: (error as Error).message };
    }
    render();
}

function renderRun(run: WizardState): HTMLElement {
    const section = el('section', 'setup-run');
    const head = el('div', 'setup-run-head');
    head.appendChild(el('h3', '', wizardTitle(run.Wizard, run.Title)));
    const parameterText = Object.entries(run.Parameters).map(([name, value]) => `${name} ${value}`).join(', ');
    if (parameterText) head.appendChild(el('span', 'st-label', parameterText));
    section.appendChild(head);

    const active = wizardIsActive(run);
    const step = run.Step;
    if (step.Title) section.appendChild(el('h4', 'setup-step-title', stepText(step, 'title', step.Title)));
    if (step.Text) renderDescription(section, stepText(step, 'text', step.Text));

    const waiting = run.Phase === 'WAITING_FOR_ANSWER' && answeredSequence !== run.Sequence;
    const inputs = new Map<string, () => number | string>();
    for (const widget of step.Widgets) {
        const node = renderWidget(run, widget, waiting, inputs);
        if (node) section.appendChild(node);
    }

    if (run.Phase === 'WORKING' || run.Phase === 'STARTING' || (run.Phase === 'WAITING_FOR_ANSWER' && !waiting)) {
        section.appendChild(el('p', 'setup-working', t('ui.setup.working', 'Working…')));
    }
    if (run.Phase === 'FINISHED') section.appendChild(el('p', 'setup-outcome', t('ui.setup.finished', 'Setup wizard finished.')));
    if (run.Phase === 'CANCELLED') section.appendChild(el('p', 'setup-outcome', t('ui.setup.cancelled', 'Setup wizard cancelled.')));
    if (run.Phase === 'FAILED') {
        section.appendChild(el('p', 'setup-reason', t('ui.setup.failed', 'Setup wizard failed: {message}', { message: run.Message })));
    }
    if (feedback) section.appendChild(el('p', 'setup-reason', feedback));

    const actions = el('div', 'setup-actions');
    for (const action of step.Actions) {
        const style = action.Style === 'Primary' ? 'btn-primary' : action.Style === 'Danger' ? 'btn-danger' : 'btn-secondary';
        const label = t(wizardKey(run.Wizard, 'action', action.ID), action.Label);
        actions.appendChild(button(label, `btn ${style}`, () => {
            // An answer carries every input, so none is sent while the browser finds one invalid, such as a number out
            // of its range. An empty number field is valid, and is sent as no value.
            const invalid = Array.from(section.querySelectorAll('input')).find(input => !input.checkValidity());
            if (invalid) {
                invalid.reportValidity();
                return;
            }
            void answer(run, action.ID, collect(inputs));
        }, !waiting));
    }
    if (active) {
        actions.appendChild(button(t('ui.setup.cancel', 'Cancel wizard'), 'btn btn-danger', () => void cancelRun()));
    } else {
        actions.appendChild(button(t('ui.setup.close', 'Close'), 'btn btn-secondary', () => void dismiss(run)));
    }
    section.appendChild(actions);
    return section;
}

function collect(inputs: Map<string, () => number | string>): Record<string, number | string> {
    const values: Record<string, number | string> = {};
    inputs.forEach((read, id) => {
        values[id] = read();
    });
    return values;
}

async function answer(run: WizardState, action: string, values: Record<string, number | string | boolean>) {
    feedback = '';
    answeredSequence = run.Sequence;
    render();
    try {
        await answerWizard(run.Run, run.Sequence, action, values);
    } catch (error) {
        answeredSequence = null;
        feedback = (error as Error).message;
        render();
    }
}

async function cancelRun() {
    if (!state || !wizardIsActive(state)) return;
    feedback = '';
    try {
        await cancelWizard(state.Run);
    } catch (error) {
        feedback = (error as Error).message;
        render();
    }
}

async function dismiss(run: WizardState) {
    feedback = '';
    try {
        await dismissWizard(run.Run);
    } catch (error) {
        feedback = (error as Error).message;
    }
    render();
}

type WizardWidgetOf<K extends WizardWidget['Kind']> = Extract<WizardWidget, { Kind: K }>;

/** Return Widget's control in the step on show in Run, which Make makes when the step is first drawn. */
function stepControl<T extends StepControl>(run: WizardState, widget: WizardWidget, make: () => T): T {
    if (stepControls?.run !== run.Run || stepControls.sequence !== run.Sequence) {
        stepControls = { run: run.Run, sequence: run.Sequence, controls: new Map() };
    }
    // The key holds the kind, so that a control is only put back for the kind of widget that it was made for.
    const key = `${widget.Kind} ${widget.ID}`;
    const existing = stepControls.controls.get(key);
    if (existing) return existing as T;
    const control = make();
    stepControls.controls.set(key, control);
    return control;
}

function renderWidget(
    run: WizardState, widget: WizardWidget, enabled: boolean, inputs: Map<string, () => number | string>
): HTMLElement | null {
    const label = widget.Label ? t(wizardKey(run.Wizard, 'widget', widget.ID || widget.Label, 'label'), widget.Label) : '';
    switch (widget.Kind) {
        case 'Text': {
            const node = el('div', 'setup-text');
            if (label) node.appendChild(el('span', 'st-label', label));
            renderDescription(node, widget.Markup);
            return node;
        }
        case 'Readout': {
            const node = el('div', 'setup-readout');
            node.appendChild(el('span', 'st-label', label));
            node.appendChild(el('span', 'setup-readout-value', widget.Unit ? `${widget.Value} ${widget.Unit}` : widget.Value));
            return node;
        }
        case 'Number_Input': {
            const node = el('label', 'setup-parameter');
            node.appendChild(el('span', 'st-label', widget.Unit ? `${label} (${widget.Unit})` : label));
            const { Minimum, Maximum, Default } = widget;
            const input = stepControl(run, widget, () => {
                const control = el('input');
                control.type = 'number';
                control.step = 'any';
                if (Minimum !== null) control.min = String(Minimum);
                if (Maximum !== null) control.max = String(Maximum);
                control.value = Default === null ? '' : String(Default);
                return control;
            });
            input.disabled = !enabled;
            inputs.set(widget.ID, () => input.valueAsNumber);
            node.appendChild(input);
            return node;
        }
        case 'Choice': {
            const node = el('label', 'setup-parameter');
            node.appendChild(el('span', 'st-label', label));
            const { Options, Default_Index } = widget;
            const select = stepControl(run, widget, () => {
                const control = el('select');
                Options.forEach(option => {
                    const optionNode = el('option', '', option);
                    optionNode.value = option;
                    control.appendChild(optionNode);
                });
                const defaultOption = Options[Default_Index - 1];
                if (defaultOption !== undefined) control.value = defaultOption;
                return control;
            });
            select.disabled = !enabled;
            inputs.set(widget.ID, () => select.value);
            node.appendChild(select);
            return node;
        }
        case 'Jog':
            return renderJog(run, widget, label, enabled);
        case 'Plot':
            return renderPlot(run, widget, label);
        case 'Table': {
            const table = el('table', 'setup-table');
            if (label) table.appendChild(el('caption', 'st-label', label));
            const head = el('tr');
            widget.Columns.forEach(column => head.appendChild(el('th', '', column)));
            table.appendChild(head);
            widget.Rows.forEach(row => {
                const tr = el('tr');
                row.forEach(cell => tr.appendChild(el('td', '', cell)));
                table.appendChild(tr);
            });
            return table;
        }
    }
    return null;
}

function renderJog(run: WizardState, widget: WizardWidgetOf<'Jog'>, label: string, enabled: boolean): HTMLElement {
    const node = el('div', 'setup-jog');
    node.appendChild(el('span', 'st-label', label));
    const steps = widget.Steps.filter((step): step is number => step !== null && step > 0);
    if (!jogSteps.has(widget.ID) || !steps.includes(jogSteps.get(widget.ID)!)) jogSteps.set(widget.ID, steps[0] ?? 1);

    const sizes = el('div', 'segmented');
    sizes.setAttribute('role', 'group');
    for (const step of steps) {
        const size = button(formatNumber(step, widget.Unit), 'btn btn-sm', () => {
            jogSteps.set(widget.ID, step);
            render();
        });
        size.setAttribute('aria-pressed', String(jogSteps.get(widget.ID) === step));
        sizes.appendChild(size);
    }
    node.appendChild(sizes);

    const moves = el('div', 'setup-jog-moves');
    for (const direction of [-1, 1]) {
        const text = direction < 0 ? t('ui.setup.jogNegative', '− Move') : t('ui.setup.jogPositive', '+ Move');
        moves.appendChild(button(text, 'btn btn-secondary', () => {
            void answer(run, widget.ID, { Distance: direction * (jogSteps.get(widget.ID) ?? 0) });
        }, !enabled));
    }
    node.appendChild(moves);
    return node;
}

function themeColor(token: string): string {
    return getComputedStyle(document.documentElement).getPropertyValue(token).trim() || '#000';
}

const SERIES_COLORS = ['--ink', '--rev', '--caution', '--fault'];

// The range that holds Values, widened on each side by Pad of its span, or by 1 if the values are all equal.
function plotRange(values: (number | null)[], pad: number): uPlot.Range.MinMax {
    const present = values.filter((v): v is number => v !== null);
    if (!present.length) return [0, 1];
    const low = Math.min(...present);
    const high = Math.max(...present);
    const margin = high > low ? (high - low) * pad : 1;
    return [low - margin, high + margin];
}

function renderPlot(run: WizardState, widget: WizardWidgetOf<'Plot'>, label: string): HTMLElement {
    const node = el('figure', 'setup-plot');
    if (label) node.appendChild(el('figcaption', 'st-label', label));
    const host = el('div', 'setup-plot-host');
    node.appendChild(host);

    // Each series is drawn as its own set of points (uPlot's faceted mode) rather than on one shared X axis, as a
    // series may hold several readings at the same X, such as repeated readings at one motor position. uPlot's faceted
    // mode takes its X scale from the first series, so a plot always has one, even if it is empty and unnamed.
    const names = widget.Series.length ? widget.Series : [''];
    const series = run.Plots[widget.ID] ?? [];
    const points: [number[], number[]][] = names.map((_, i) => {
        const xs: number[] = [];
        const ys: number[] = [];
        for (const [x, y] of series[i] ?? []) {
            if (typeof x === 'number' && typeof y === 'number') {
                xs.push(x);
                ys.push(y);
            }
        }
        return [xs, ys];
    });
    const everyIndex = points.map(([xs]) => xs.map((_, i) => i));
    // There is no shared X value to put the cursor on, so each series shows its reading nearest to the pointer.
    const nearestPoint = (u: uPlot, seriesIdx: number): number | null => {
        const [xs, ys] = points[seriesIdx - 1] ?? [[], []];
        const left = u.cursor.left ?? -1;
        const top = u.cursor.top ?? -1;
        if (left < 0 || top < 0) return null;
        let nearest: number | null = null;
        let nearestDistance = Infinity;
        for (let i = 0; i < xs.length; i++) {
            const distance = Math.hypot(u.valToPos(xs[i], 'x') - left, u.valToPos(ys[i], 'y') - top);
            if (distance < nearestDistance) {
                nearest = i;
                nearestDistance = distance;
            }
        }
        return nearest;
    };

    const lines = widget.Lines.filter(line => line.Value !== null);
    const axisLabel = (axis: 'x_label' | 'y_label', text: string, unit: string) => {
        const translated = text ? t(wizardKey(run.Wizard, 'widget', widget.ID, axis), text) : '';
        return unit ? `${translated} (${unit})` : translated;
    };
    const xLabel = axisLabel('x_label', widget.X_Label, widget.X_Unit);
    const yLabel = axisLabel('y_label', widget.Y_Label, widget.Y_Unit);
    const opts: uPlot.Options = {
        mode: 2,
        width: 640,
        height: PLOT_HEIGHT,
        legend: { show: widget.Series.length > 0 },
        cursor: { drag: { x: false, y: false }, dataIdx: nearestPoint },
        scales: {
            // uPlot's faceted mode leaves the X range empty when every reading has the same X.
            x: {
                time: false,
                range: (_u: uPlot, min: number | null, max: number | null) => plotRange([min, max], 0),
            },
            // Keep the marker lines on the plot even when no reading reaches them.
            y: {
                range: (_u: uPlot, min: number | null, max: number | null) =>
                    plotRange([...lines.map(line => line.Value), min, max], 0.05),
            },
        },
        series: [
            {},
            ...names.map((name, i) => ({
                label: name,
                stroke: () => themeColor(SERIES_COLORS[i % SERIES_COLORS.length]),
                width: 0,
                paths: () => null,
                // A faceted series has no visible index range, so the points to draw are listed.
                points: {
                    show: true,
                    size: 4,
                    fill: () => themeColor(SERIES_COLORS[i % SERIES_COLORS.length]),
                    filter: () => everyIndex[i],
                },
                // The legend has no X row in faceted mode, so each series shows the X of its reading too.
                value: (_u: uPlot, _raw: number, _seriesIdx: number, idx: number | null) => {
                    if (idx === null) return '—';
                    const [xs, ys] = points[i];
                    return `${formatNumber(xs[idx], widget.X_Unit)}, ${formatNumber(ys[idx], widget.Y_Unit)}`;
                },
            })),
        ],
        axes: [
            { label: xLabel, stroke: () => themeColor('--ink-muted') },
            { label: yLabel, stroke: () => themeColor('--ink-muted') },
        ],
        hooks: {
            draw: [
                (u: uPlot) => {
                    const ctx = u.ctx;
                    ctx.save();
                    ctx.strokeStyle = themeColor('--fault');
                    ctx.fillStyle = themeColor('--fault');
                    ctx.setLineDash([6, 4]);
                    ctx.lineWidth = 1.5 * devicePixelRatio;
                    ctx.font = `${12 * devicePixelRatio}px sans-serif`;
                    // uPlot leaves the alignment of its last axis labels set.
                    ctx.textAlign = 'left';
                    ctx.textBaseline = 'bottom';
                    for (const line of lines) {
                        const y = u.valToPos(line.Value!, 'y', true);
                        ctx.beginPath();
                        ctx.moveTo(u.bbox.left, y);
                        ctx.lineTo(u.bbox.left + u.bbox.width, y);
                        ctx.stroke();
                        ctx.fillText(line.Label, u.bbox.left + 4 * devicePixelRatio, y - 4 * devicePixelRatio);
                    }
                    ctx.restore();
                },
            ],
        },
    };
    // uPlot's types only describe aligned data; faceted data starts with null in place of the shared X values.
    const plot = new uPlot(opts, [null, ...points] as unknown as uPlot.AlignedData, host);
    plots.push({ plot, host });
    plotResizeObserver.observe(host);
    return node;
}
