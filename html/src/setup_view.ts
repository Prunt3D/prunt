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
        if (typeof revision !== 'number' || revision === wizardListRevision) return;
        wizardListRevision = revision;
        void refresh();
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

async function refresh() {
    const request = ++refreshes;
    const updatesBefore = wizardUpdates;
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
        view.replaceChildren();
        if (state && state.Phase !== 'NO_RUN') view.appendChild(renderRun(state));
        view.appendChild(renderList());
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
        section.appendChild(el('p', 'description', t('ui.setup.none', 'The running modules offer no setup wizards.')));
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
        if (busy) start.title = t('ui.setup.busy', 'Another setup wizard is running.');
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
    if (run.Phase === 'FINISHED') section.appendChild(el('p', 'setup-outcome', t('ui.setup.finished', 'The wizard has finished.')));
    if (run.Phase === 'CANCELLED') section.appendChild(el('p', 'setup-outcome', t('ui.setup.cancelled', 'The wizard was cancelled.')));
    if (run.Phase === 'FAILED') {
        section.appendChild(el('p', 'setup-reason', t('ui.setup.failed', 'The wizard failed: {message}', { message: run.Message })));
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
            const input = el('input');
            input.type = 'number';
            input.step = 'any';
            if (widget.Minimum !== null) input.min = String(widget.Minimum);
            if (widget.Maximum !== null) input.max = String(widget.Maximum);
            input.value = widget.Default === null ? '' : String(widget.Default);
            input.disabled = !enabled;
            inputs.set(widget.ID, () => input.valueAsNumber);
            node.appendChild(input);
            return node;
        }
        case 'Choice': {
            const node = el('label', 'setup-parameter');
            node.appendChild(el('span', 'st-label', label));
            const select = el('select');
            widget.Options.forEach(option => {
                const optionNode = el('option', '', option);
                optionNode.value = option;
                select.appendChild(optionNode);
            });
            const defaultOption = widget.Options[widget.Default_Index - 1];
            if (defaultOption !== undefined) select.value = defaultOption;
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

function renderPlot(run: WizardState, widget: WizardWidgetOf<'Plot'>, label: string): HTMLElement {
    const node = el('figure', 'setup-plot');
    if (label) node.appendChild(el('figcaption', 'st-label', label));
    const host = el('div', 'setup-plot-host');
    node.appendChild(host);

    // uPlot wants one shared X axis, so the series are merged onto the union of their X values, with gaps.
    const series = run.Plots[widget.ID] ?? [];
    const xs = Array.from(new Set(series.flatMap(points => points.map(point => point[0])).filter(
        (x): x is number => x !== null))).sort((a, b) => a - b);
    const index = new Map(xs.map((x, i) => [x, i]));
    const data: (number | null)[][] = [xs];
    series.forEach(points => {
        const ys: (number | null)[] = new Array(xs.length).fill(null);
        points.forEach(([x, y]) => {
            if (x !== null && index.has(x)) ys[index.get(x)!] = y;
        });
        data.push(ys);
    });
    while (data.length - 1 < widget.Series.length) data.push(new Array(xs.length).fill(null));

    const lines = widget.Lines.filter(line => line.Value !== null);
    const axisLabel = (axis: 'x_label' | 'y_label', text: string, unit: string) => {
        const translated = text ? t(wizardKey(run.Wizard, 'widget', widget.ID, axis), text) : '';
        return unit ? `${translated} (${unit})` : translated;
    };
    const xLabel = axisLabel('x_label', widget.X_Label, widget.X_Unit);
    const yLabel = axisLabel('y_label', widget.Y_Label, widget.Y_Unit);
    const opts: uPlot.Options = {
        width: 640,
        height: PLOT_HEIGHT,
        legend: { show: true },
        cursor: { drag: { x: false, y: false } },
        scales: {
            x: { time: false },
            // Keep the marker lines on the plot even when no reading reaches them.
            y: {
                range: (_u: uPlot, min: number | null, max: number | null): uPlot.Range.MinMax => {
                    const values = [...lines.map(line => line.Value!), ...[min, max].filter((v): v is number => v !== null)];
                    if (!values.length) return [0, 1];
                    const low = Math.min(...values);
                    const high = Math.max(...values);
                    const pad = (high - low) * 0.05 || 1;
                    return [low - pad, high + pad];
                },
            },
        },
        series: [
            { label: xLabel },
            ...widget.Series.map((name, i) => ({
                label: name,
                stroke: () => themeColor(SERIES_COLORS[i % SERIES_COLORS.length]),
                width: 0,
                paths: () => null,
                points: { show: true, size: 4, fill: () => themeColor(SERIES_COLORS[i % SERIES_COLORS.length]) },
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
    const plot = new uPlot(opts, data as uPlot.AlignedData, host);
    plots.push({ plot, host });
    plotResizeObserver.observe(host);
    return node;
}
