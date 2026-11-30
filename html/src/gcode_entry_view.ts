import { fetchGcodeSchema, runCommand } from './api.js';
import { GcodeCommandUpdate, wsClient } from './ws.js';
import {
    onLocaleChange,
    t,
    translateGcodeArgumentDescription,
    translateGcodeArgumentLabel,
    translateGcodeCommandDescription,
    translateGcodeCommandName,
    translateGcodeModuleLabel,
    translateSchemaKind
} from './localization.js';

type GcodeArgumentDefinition = {
    Allowed_Kinds: string[];
    Description: string;
};

type GcodeCommand = {
    Identifier: {
        Argument: string;
        Number: number;
    };
    Name: string;
    Description: string;
    Arguments?: Record<string, GcodeArgumentDefinition>;
};

type GcodeSchema = Record<string, GcodeCommand[]>;

type IndexedGcodeCommand = {
    moduleName: string;
    command: GcodeCommand;
    identifier: string;
};

type EntryState = {
    commandFragment: string;
    commandResolved: boolean;
    commandMatches: IndexedGcodeCommand[];
    exactCommandMatches: IndexedGcodeCommand[];
    currentArgumentFragment: string;
    usedArguments: Set<string>;
};

// Lost is a command that had not ended when the connection dropped. The server does not replay updates sent while the
// page was disconnected, so it may have ended then, and nothing would say so.
type CommandCardState = 'Submitting' | 'Queued' | 'Running' | 'Lost' | 'Completed' | 'Cancelled' | 'Failed';

type HistoryEntry = {
    localId: number;
    command: string;
    commandId?: string;
    state: CommandCardState;
    outputs: string[];
    failureMessage?: string;
    // Whether updates for this command may have been sent while the page was disconnected. It stays set when a later
    // update arrives, as the output may still be incomplete.
    updatesMissed: boolean;
};

// The parts of a command's card that change after it is made. A card's elements are made once and then updated in
// place, so a selection the user is making in a command's text survives updates to that command and to others.
type CommandCardView = {
    card: HTMLElement;
    state: HTMLElement;
    output: HTMLElement | null;
    shownOutputs: number;
    note: HTMLElement | null;
    failure: HTMLElement | null;
};

const MAX_COMMAND_CANDIDATES = 8;
const MAX_UNMATCHED_COMMAND_IDS = 512;
const HISTORY_FOLLOW_THRESHOLD_PX = 48;

// A command identifier at the start of the input and the text after it. A letter with a number, such as the G1 in
// G1X10, is an identifier even when arguments follow it without a space, and a letter on its own is the start of one.
// A letter followed by another letter starts a name search such as `input` or `Düse`, so it does not match.
const COMMAND_IDENTIFIER_PATTERN = /^([A-Za-z](?:\d+|(?!\p{L})))(.*)$/u;

let indexedCommands: IndexedGcodeCommand[] = [];
let schemaReady = false;
let schemaLoadFailed = false;
let popupShouldBeVisible = false;
let commandHistory: HistoryEntry[] = [];
let nextLocalCommandId = 1;
// Whether the reader left the history at its end, so new output keeps it there. It is tracked from scroll events rather
// than read from the history when output arrives, as a hidden history has no size and a resize moves the end without
// a scroll event.
let followHistory = true;
const commandsById = new Map<string, HistoryEntry>();
const commandCardViews = new WeakMap<HistoryEntry, CommandCardView>();
// Updates for an ID that no reply has carried yet, each with the connection it arrived on.
type BufferedCommandUpdate = GcodeCommandUpdate & { connection: number | null };
const unmatchedCommandUpdates = new Map<string, BufferedCommandUpdate[]>();

export function initGcodeEntryView() {
    const input = document.getElementById('gcode-entry-input') as HTMLInputElement | null;
    const sendButton = document.getElementById('btn-send-gcode');
    const popup = document.getElementById('gcode-entry-popup');
    const history = document.getElementById('gcode-entry-history');
    const status = document.getElementById('gcode-entry-status');
    const view = document.getElementById('gcode-entry-view');

    if (!input || !sendButton || !popup || !history || !status || !view) return;

    const render = () => {
        renderPopup(input, popup);
        renderHistory(history);
        renderStatus(status);
    };

    const updateFollowHistory = () => {
        if (history.clientHeight > 0) {
            followHistory = isHistoryAtEnd(history);
        }
    };
    history.addEventListener('scroll', updateFollowHistory);

    // The browser fires no scroll event when the end of the history moves without scrollTop moving: when the window
    // or the popup above the input on narrow screens resizes the history, or when output arrives while the view is
    // hidden. The history is brought back to its end on every resize, and whenever the view is shown, as leaving and
    // coming back before the browser reports the hidden size leaves the resize observer nothing new to report.
    const recheckHistory = () => {
        if (followHistory) {
            history.scrollTop = history.scrollHeight;
        }
        updateFollowHistory();
    };
    new ResizeObserver(recheckHistory).observe(history);
    new MutationObserver(() => {
        if (view.classList.contains('active')) recheckHistory();
    }).observe(view, { attributes: true, attributeFilter: ['class'] });

    sendButton.addEventListener('click', async () => {
        const command = input.value.trim();
        if (!command) return;

        // A command just sent is shown even when the history was scrolled back, along with the output that follows.
        followHistory = true;

        const entry: HistoryEntry = {
            localId: nextLocalCommandId++,
            command,
            state: 'Submitting',
            outputs: [],
            updatesMissed: false
        };
        commandHistory = [...commandHistory, entry];
        input.value = '';
        render();

        // The command's updates can only be sent once the server has accepted it, so none were missed if the same
        // connection stayed open from now until the reply arrives. The disconnected handler covers the time after.
        const connection = wsClient.currentConnection();
        try {
            const submission = await runCommand(command);
            entry.commandId = submission.ID;
            entry.state = 'Queued';
            commandsById.set(submission.ID, entry);

            const bufferedUpdates = unmatchedCommandUpdates.get(submission.ID) || [];
            unmatchedCommandUpdates.delete(submission.ID);
            // Each change of connection is taken as lost where it happened among the updates, so an update that came
            // after it still shows the command running, and a final update still says that output may be missing.
            let lastConnection = connection;
            for (const update of bufferedUpdates) {
                if (update.connection !== lastConnection) markUpdatesMissed(entry);
                lastConnection = update.connection;
                applyCommandUpdate(entry, update);
            }
            if (lastConnection === null || wsClient.currentConnection() !== lastConnection) {
                markUpdatesMissed(entry);
            }
            render();
        } catch (error) {
            console.error(error);
            entry.state = 'Failed';
            entry.failureMessage = error instanceof Error
                ? error.message
                : t('ui.control.sendFailed', 'Could not send the command.');
            render();
        }
    });

    input.addEventListener('keydown', event => {
        if (event.key === 'Enter') {
            event.preventDefault();
            sendButton.click();
            return;
        }

        if (event.key === 'Escape') {
            event.preventDefault();
            popupShouldBeVisible = false;
            renderPopup(input, popup);
        }
    });

    // These only change the popup, so they render nothing else.
    input.addEventListener('input', () => {
        popupShouldBeVisible = true;
        renderPopup(input, popup);
    });
    input.addEventListener('focus', () => {
        popupShouldBeVisible = true;
        renderPopup(input, popup);
    });
    input.addEventListener('blur', () => {
        window.setTimeout(() => {
            popupShouldBeVisible = false;
            renderPopup(input, popup);
        }, 150);
    });

    onLocaleChange(render);
    wsClient.on('gcodeCommand', (update: GcodeCommandUpdate) => {
        if (!isGcodeCommandUpdate(update)) return;

        const entry = commandsById.get(update.ID);
        if (entry) {
            applyCommandUpdate(entry, update);
            renderHistory(history);
        } else {
            bufferUnmatchedCommandUpdate(update);
        }
    });
    // A command still being submitted is checked when the reply arrives, as it has no ID to match updates to yet.
    // This also runs after each failed reconnection attempt, when the commands it marks are already Lost.
    wsClient.on('disconnected', () => {
        let changed = false;
        for (const entry of commandHistory) {
            if (entry.state === 'Queued' || entry.state === 'Running') {
                markUpdatesMissed(entry);
                changed = true;
            }
        }
        if (changed) renderHistory(history);
    });
    render();
    void loadSchema(render);
}

function isGcodeCommandUpdate(value: GcodeCommandUpdate): boolean {
    return Boolean(value)
        && typeof value.ID === 'string'
        && ['Running', 'Output', 'Completed', 'Cancelled', 'Failed'].includes(value.Kind)
        && (value.Message === undefined || typeof value.Message === 'string');
}

function commandHasEnded(entry: HistoryEntry): boolean {
    return entry.state === 'Completed' || entry.state === 'Cancelled' || entry.state === 'Failed';
}

function markUpdatesMissed(entry: HistoryEntry) {
    if (commandHasEnded(entry)) return;

    entry.updatesMissed = true;
    entry.state = 'Lost';
}

// A Lost command still takes updates, as one still running when the page reconnects sends the rest of them.
function applyCommandUpdate(entry: HistoryEntry, update: GcodeCommandUpdate) {
    if (commandHasEnded(entry)) {
        return;
    }

    if (update.Kind === 'Output') {
        entry.outputs.push(update.Message || '');
        // The server only sends output after a command's Running update and before it ends.
        if (entry.state === 'Lost') entry.state = 'Running';
        return;
    }

    entry.state = update.Kind;
    if (update.Kind === 'Failed') {
        entry.failureMessage = update.Message || t('ui.gcodeEntry.failed', 'Command failed.');
    }
}

function bufferUnmatchedCommandUpdate(update: GcodeCommandUpdate) {
    let updates = unmatchedCommandUpdates.get(update.ID);
    if (!updates) {
        evictUnmatchedCommandUpdatesIfNeeded();
        updates = [];
        unmatchedCommandUpdates.set(update.ID, updates);
    }
    updates.push({ ...update, connection: wsClient.currentConnection() });
}

function evictUnmatchedCommandUpdatesIfNeeded() {
    if (unmatchedCommandUpdates.size < MAX_UNMATCHED_COMMAND_IDS) return;

    const terminalKinds = new Set<GcodeCommandUpdate['Kind']>(['Completed', 'Cancelled', 'Failed']);
    for (const [id, updates] of unmatchedCommandUpdates) {
        if (updates.some(update => terminalKinds.has(update.Kind))) {
            unmatchedCommandUpdates.delete(id);
            return;
        }
    }

    const oldestId = unmatchedCommandUpdates.keys().next().value as string | undefined;
    if (oldestId !== undefined) {
        unmatchedCommandUpdates.delete(oldestId);
    }
}

async function loadSchema(onChange: () => void) {
    schemaReady = false;
    schemaLoadFailed = false;
    onChange();

    try {
        const schema = await fetchGcodeSchema() as GcodeSchema;
        indexedCommands = buildCommandIndex(schema);
        schemaReady = true;
    } catch (error) {
        console.error('Failed to fetch gcode schema for entry view', error);
        indexedCommands = [];
        schemaLoadFailed = true;
    }

    onChange();
}

function buildCommandIndex(schema: GcodeSchema): IndexedGcodeCommand[] {
    const commands: IndexedGcodeCommand[] = [];

    for (const [moduleName, moduleCommands] of Object.entries(schema)) {
        if (!Array.isArray(moduleCommands)) continue;

        for (const command of moduleCommands) {
            commands.push({
                moduleName,
                command,
                identifier: formatCommandIdentifier(command)
            });
        }
    }

    return commands.sort((left, right) => {
        const letterOrder = left.command.Identifier.Argument.localeCompare(right.command.Identifier.Argument);
        if (letterOrder !== 0) return letterOrder;
        return left.command.Identifier.Number - right.command.Identifier.Number;
    });
}

function formatCommandIdentifier(command: GcodeCommand): string {
    return `${command.Identifier.Argument}${command.Identifier.Number}`.toUpperCase();
}

function analyzeInput(value: string): EntryState {
    const trimmedStart = value.trimStart();
    const commandMatch = trimmedStart.match(COMMAND_IDENTIFIER_PATTERN);
    // A name search such as `move` ends at a comment as well as at whitespace, so `move;note` still searches for move.
    const commandFragment = (commandMatch?.[1] || trimmedStart.match(/^[^\s;]*/)?.[0] || '').toUpperCase();
    const rawArgumentSource = commandMatch?.[2] || '';
    const commandResolved = /^[\s;A-Za-z]/.test(rawArgumentSource);
    const exactCommandMatches = indexedCommands.filter(command => command.identifier === commandFragment);
    const commandMatches = findCommandMatches(commandFragment);
    const argumentSource = commandResolved ? rawArgumentSource : '';
    const { tokens: argumentTokens, trailingToken } = tokenizeArgumentSource(argumentSource);
    const usedArguments = new Set<string>();

    for (const token of argumentTokens) {
        const match = token.match(/^[A-Za-z]/);
        if (match) {
            usedArguments.add(match[0].toUpperCase());
        }
    }

    let currentArgumentFragment = '';
    if (exactCommandMatches.length > 0 && /^[A-Za-z]+$/.test(trailingToken)) {
        currentArgumentFragment = trailingToken.toUpperCase();
    }

    return {
        commandFragment,
        commandResolved,
        commandMatches,
        exactCommandMatches,
        currentArgumentFragment,
        usedArguments
    };
}

type ArgumentTokens = {
    tokens: string[];
    // The last token when the source ends inside it, otherwise ''.
    trailingToken: string;
    // The first unquoted `;` and the rest of the source, which the server ignores.
    comment: string;
    // The delimiter of a string still open at the end of the source, otherwise ''.
    openQuote: string;
};

// Mirrors Prunt.Gcode_Arguments.Parse_Arguments closely enough for autocomplete: a quoted string is part of the
// token it starts in, so its letters, whitespace and semicolons never start a new argument or a comment.
function tokenizeArgumentSource(argumentSource: string): ArgumentTokens {
    const tokens: string[] = [];
    let currentToken = '';
    let openQuote = '';
    let comment = '';

    const source = argumentSource.trimStart();
    for (let index = 0; index < source.length; index++) {
        const character = source[index];

        if (openQuote) {
            currentToken += character;
            if (character === openQuote) {
                openQuote = '';
            }
            continue;
        }

        if (character === ';') {
            comment = source.slice(index);
            break;
        }

        if (/\s/.test(character)) {
            if (currentToken) {
                tokens.push(currentToken);
                currentToken = '';
            }
            continue;
        }

        if (/^[A-Za-z]$/.test(character) && currentToken.length > 0) {
            tokens.push(currentToken);
            currentToken = '';
        }

        if (character === '"' || character === "'") {
            openQuote = character;
        }
        currentToken += character;
    }

    const trailingToken = comment ? '' : currentToken;
    if (currentToken) {
        tokens.push(currentToken);
    }

    return { tokens, trailingToken, comment, openQuote };
}

function findCommandMatches(fragment: string): IndexedGcodeCommand[] {
    if (!schemaReady) return [];

    if (!fragment) {
        return indexedCommands.slice(0, MAX_COMMAND_CANDIDATES);
    }

    const upperFragment = fragment.toUpperCase();
    const exactIdentifierMatches = indexedCommands.filter(command => command.identifier === upperFragment);
    const prefixIdentifierMatches = indexedCommands.filter(command => command.identifier.startsWith(upperFragment) && command.identifier !== upperFragment);
    const namedMatches = indexedCommands.filter(command => {
        const translatedName = translateGcodeCommandName(command.identifier, command.command.Name);
        return translatedName.toUpperCase().includes(upperFragment) && !command.identifier.startsWith(upperFragment);
    });

    return [...exactIdentifierMatches, ...prefixIdentifierMatches, ...namedMatches].slice(0, MAX_COMMAND_CANDIDATES);
}

function renderStatus(status: HTMLElement) {
    if (schemaLoadFailed) {
        status.className = 'gcode-entry-status error-message';
        status.textContent = t('ui.gcodeEntry.loadFailed', 'Could not load the G-code command list.');
        return;
    }

    if (!schemaReady) {
        status.className = 'gcode-entry-status text-muted';
        status.textContent = t('ui.gcodeEntry.loading', 'Loading G-code reference…');
        return;
    }

    status.className = 'gcode-entry-status text-muted';
    status.textContent = t('ui.gcodeEntry.subtitle', 'Type a G-code command to see matching commands and available arguments.');
}

function isHistoryAtEnd(history: HTMLElement): boolean {
    return history.scrollHeight - history.scrollTop - history.clientHeight < HISTORY_FOLLOW_THRESHOLD_PX;
}

function renderHistory(history: HTMLElement) {
    if (commandHistory.length === 0) {
        const empty = document.createElement('div');
        empty.className = 'gcode-entry-history-empty';
        empty.textContent = t('ui.gcodeEntry.historyEmpty', 'Sent commands will appear here.');
        history.replaceChildren(empty);
        return;
    }

    // Cards already in place are left there, as moving one would also lose a selection in it.
    let next = history.firstElementChild;
    for (const entry of commandHistory) {
        let view = commandCardViews.get(entry);
        if (!view) {
            view = createCommandCard(entry);
            commandCardViews.set(entry, view);
        }
        updateCommandCard(view, entry);

        if (view.card === next) {
            next = next.nextElementSibling;
        } else {
            history.insertBefore(view.card, next);
        }
    }
    // Only the empty-history message can be left over, as commands are never removed from the history.
    while (next) {
        const stale = next;
        next = next.nextElementSibling;
        stale.remove();
    }

    if (followHistory) {
        history.scrollTop = history.scrollHeight;
    }
}

function createCommandCard(entry: HistoryEntry): CommandCardView {
    const card = document.createElement('article');
    card.dataset.localCommandId = entry.localId.toString();

    const header = document.createElement('div');
    header.className = 'gcode-entry-command-header';

    const command = document.createElement('code');
    command.className = 'gcode-entry-command-text';
    command.textContent = `> ${entry.command}`;
    header.appendChild(command);

    const state = document.createElement('span');
    state.className = 'gcode-entry-command-state';
    header.appendChild(state);
    card.appendChild(header);

    return { card, state, output: null, shownOutputs: 0, note: null, failure: null };
}

// An entry only ever gains output lines, a note and a failure message, so the card only ever gains their elements.
// They go in the order output, note, failure, whichever arrives first.
function updateCommandCard(view: CommandCardView, entry: HistoryEntry) {
    const className = `gcode-entry-command-card state-${entry.state.toLowerCase()}`;
    if (view.card.className !== className) view.card.className = className;
    setTextIfChanged(view.state, commandStateLabel(entry.state));

    if (entry.outputs.length > view.shownOutputs) {
        if (!view.output) {
            view.output = document.createElement('div');
            view.output.className = 'gcode-entry-command-output';
            view.card.insertBefore(view.output, view.note ?? view.failure);
        }
        for (const message of entry.outputs.slice(view.shownOutputs)) {
            const line = document.createElement('pre');
            line.textContent = message;
            view.output.appendChild(line);
        }
        view.shownOutputs = entry.outputs.length;
    }

    if (entry.updatesMissed) {
        if (!view.note) {
            view.note = document.createElement('p');
            view.note.className = 'gcode-entry-command-note';
            view.card.insertBefore(view.note, view.failure);
        }
        setTextIfChanged(view.note, entry.state === 'Lost'
            ? t('ui.gcodeEntry.lostNote', 'The connection dropped before this command finished, so its result is unknown.')
            : t('ui.gcodeEntry.updatesMissedNote', 'The connection dropped before this command finished, so some of its output may be missing.'));
    }

    if (entry.failureMessage) {
        if (!view.failure) {
            view.failure = document.createElement('pre');
            view.failure.className = 'gcode-entry-command-failure';
            view.card.appendChild(view.failure);
        }
        setTextIfChanged(view.failure, entry.failureMessage);
    }
}

// Setting textContent replaces the text node even when the text is the same, which would lose a selection in it.
function setTextIfChanged(element: HTMLElement, text: string) {
    if (element.textContent !== text) element.textContent = text;
}

function commandStateLabel(state: CommandCardState): string {
    switch (state) {
        case 'Submitting':
            return t('ui.gcodeEntry.submitting', 'Sending');
        case 'Queued':
            return t('ui.gcodeEntry.queued', 'Queued');
        case 'Running':
            return t('ui.gcodeEntry.running', 'Running');
        case 'Lost':
            return t('ui.gcodeEntry.lost', 'Connection lost');
        case 'Completed':
            return t('ui.gcodeEntry.completed', 'Completed');
        case 'Cancelled':
            return t('ui.gcodeEntry.cancelled', 'Cancelled');
        case 'Failed':
            return t('ui.gcodeEntry.failedState', 'Failed');
    }
}

function renderPopup(input: HTMLInputElement, popup: HTMLElement) {
    popup.replaceChildren();

    if (!popupShouldBeVisible) {
        popup.classList.remove('visible');
        return;
    }

    if (schemaLoadFailed) {
        popup.appendChild(createPopupMessage(t('ui.gcodeEntry.loadFailed', 'Could not load the G-code command list.')));
        popup.classList.add('visible');
        return;
    }

    if (!schemaReady) {
        popup.appendChild(createPopupMessage(t('ui.gcodeEntry.loading', 'Loading G-code reference…')));
        popup.classList.add('visible');
        return;
    }

    const state = analyzeInput(input.value);
    const resolvedCommands = findResolvedCommands(state);

    if (resolvedCommands.length > 0) {
        popup.appendChild(createSectionTitle(
            resolvedCommands.length === 1
                ? t('ui.gcodeEntry.currentCommand', 'Current command')
                : t('ui.gcodeEntry.matchingCommands', 'Matching commands')
        ));

        for (const command of resolvedCommands) {
            popup.appendChild(createResolvedCommandGroup(input, state, command));
        }
    } else if (state.commandMatches.length > 0) {
        popup.appendChild(createSectionTitle(t('ui.gcodeEntry.matchingCommands', 'Matching commands')));
        for (const command of state.commandMatches) {
            popup.appendChild(createCommandCandidateButton(input, command));
        }
    } else if (state.commandFragment) {
        popup.appendChild(createPopupMessage(t('ui.gcodeEntry.noMatches', 'No matching G-code commands.')));
    } else {
        popup.appendChild(createSectionTitle(t('ui.gcodeEntry.matchingCommands', 'Matching commands')));
        for (const command of indexedCommands.slice(0, MAX_COMMAND_CANDIDATES)) {
            popup.appendChild(createCommandCandidateButton(input, command));
        }
    }

    popup.classList.add('visible');
}

function findResolvedCommands(state: EntryState): IndexedGcodeCommand[] {
    if (!state.commandResolved || state.exactCommandMatches.length === 0) {
        return [];
    }

    const compatibleCommands = state.exactCommandMatches.filter(command => isCommandCompatible(command, state));
    return compatibleCommands.length > 0 ? compatibleCommands : state.exactCommandMatches;
}

function isCommandCompatible(command: IndexedGcodeCommand, state: EntryState): boolean {
    return [...state.usedArguments].every(argumentName => Boolean(command.command.Arguments?.[argumentName]));
}

function findArgumentCandidates(
    state: EntryState,
    command: IndexedGcodeCommand
): Array<[string, GcodeArgumentDefinition]> {
    if (!command.command.Arguments || !isCommandCompatible(command, state)) {
        return [];
    }

    return Object.entries(command.command.Arguments)
        .sort(([left], [right]) => left.localeCompare(right))
        .filter(([argumentName]) => {
            const upperName = argumentName.toUpperCase();
            if (state.currentArgumentFragment) {
                return upperName.startsWith(state.currentArgumentFragment)
                    && (!state.usedArguments.has(upperName) || upperName === state.currentArgumentFragment);
            }

            return !state.usedArguments.has(upperName);
        });
}

function createSectionTitle(text: string): HTMLElement {
    const title = document.createElement('div');
    title.className = 'gcode-entry-popup-title';
    title.textContent = text;
    return title;
}

function createPopupMessage(text: string): HTMLElement {
    const message = document.createElement('div');
    message.className = 'gcode-entry-popup-message';
    message.textContent = text;
    return message;
}

function createResolvedCommandGroup(
    input: HTMLInputElement,
    state: EntryState,
    command: IndexedGcodeCommand
): HTMLElement {
    const group = document.createElement('div');
    group.className = 'gcode-entry-popup-group';

    group.appendChild(createCommandCandidateButton(input, command));

    const argumentsContainer = document.createElement('div');
    argumentsContainer.className = 'gcode-entry-popup-arguments';

    const argumentsTitle = document.createElement('div');
    argumentsTitle.className = 'gcode-entry-popup-subtitle';
    argumentsTitle.textContent = t('ui.gcodeEntry.argumentCandidates', 'Available arguments');
    argumentsContainer.appendChild(argumentsTitle);

    const argumentCandidates = findArgumentCandidates(state, command);
    if (argumentCandidates.length === 0) {
        argumentsContainer.appendChild(createPopupMessage(t('ui.gcodeEntry.noArguments', 'No more arguments available for this command.')));
    } else {
        for (const [argumentName, definition] of argumentCandidates) {
            argumentsContainer.appendChild(createArgumentCandidateButton(input, command, argumentName, definition));
        }
    }

    group.appendChild(argumentsContainer);
    return group;
}

function createCommandCandidateButton(input: HTMLInputElement, indexedCommand: IndexedGcodeCommand): HTMLButtonElement {
    const button = document.createElement('button');
    button.type = 'button';
    button.className = 'gcode-entry-popup-item';

    const heading = document.createElement('div');
    heading.className = 'gcode-entry-popup-heading';

    const identifier = document.createElement('strong');
    identifier.className = 'gcode-entry-popup-identifier';
    identifier.textContent = indexedCommand.identifier;
    heading.appendChild(identifier);

    const name = document.createElement('span');
    name.className = 'gcode-entry-popup-name';
    name.textContent = translateGcodeCommandName(indexedCommand.identifier, indexedCommand.command.Name);
    heading.appendChild(name);

    const moduleName = document.createElement('span');
    moduleName.className = 'gcode-entry-popup-module';
    moduleName.textContent = translateGcodeModuleLabel(indexedCommand.moduleName, indexedCommand.moduleName);
    heading.appendChild(moduleName);

    const description = document.createElement('div');
    description.className = 'gcode-entry-popup-description';
    description.textContent = translateGcodeCommandDescription(indexedCommand.identifier, indexedCommand.command.Description || '');

    button.appendChild(heading);
    if (description.textContent) {
        button.appendChild(description);
    }

    button.addEventListener('mousedown', event => {
        event.preventDefault();
    });
    button.addEventListener('click', () => {
        const applied = applyCommandCandidate(input.value, indexedCommand.identifier);
        input.value = applied.value;
        input.focus();
        input.setSelectionRange(applied.caret, applied.caret);
        popupShouldBeVisible = true;
        renderPopup(input, document.getElementById('gcode-entry-popup') as HTMLElement);
    });

    return button;
}

function createArgumentCandidateButton(
    input: HTMLInputElement,
    indexedCommand: IndexedGcodeCommand,
    argumentName: string,
    definition: GcodeArgumentDefinition
): HTMLButtonElement {
    const button = document.createElement('button');
    button.type = 'button';
    button.className = 'gcode-entry-popup-item gcode-entry-popup-item-argument';

    const heading = document.createElement('div');
    heading.className = 'gcode-entry-popup-heading';

    const label = document.createElement('strong');
    label.className = 'gcode-entry-popup-identifier';
    label.textContent = translateGcodeArgumentLabel(indexedCommand.identifier, argumentName, argumentName);
    heading.appendChild(label);

    const types = document.createElement('span');
    types.className = 'gcode-entry-popup-types';
    const allowedKinds = definition.Allowed_Kinds.filter(kind => kind !== 'Non_Existent');
    types.textContent = `[${allowedKinds.map(kind => translateSchemaKind(kind)).join(', ')}]`;
    heading.appendChild(types);

    if (definition.Allowed_Kinds.includes('Non_Existent')) {
        const optional = document.createElement('span');
        optional.className = 'gcode-entry-popup-optional';
        optional.textContent = t('ui.gcode.optional', 'optional');
        heading.appendChild(optional);
    }

    const description = document.createElement('div');
    description.className = 'gcode-entry-popup-description';
    description.textContent = translateGcodeArgumentDescription(indexedCommand.identifier, argumentName, definition.Description || '');

    button.appendChild(heading);
    if (description.textContent) {
        button.appendChild(description);
    }

    button.addEventListener('mousedown', event => {
        event.preventDefault();
    });
    button.addEventListener('click', () => {
        const applied = applyArgumentCandidate(input.value, argumentName.toUpperCase(), definition);
        input.value = applied.value;
        input.focus();
        input.setSelectionRange(applied.caret, applied.caret);
        popupShouldBeVisible = true;
        renderPopup(input, document.getElementById('gcode-entry-popup') as HTMLElement);
    });

    return button;
}

// Returns the new input text and the caret position, which is before any comment so arguments can be typed next.
function applyCommandCandidate(existingValue: string, identifier: string): { value: string; caret: number } {
    // Only leading whitespace is dropped, as trailing whitespace may be inside a string that is still being typed.
    const trimmed = existingValue.trimStart();

    // Only the command is replaced, so compact arguments such as the X10 in G1X10, quoted strings and comments after
    // it are kept verbatim. A first word without a command number may be a name search such as `home`, and a command
    // number followed by anything but an argument or a comment, such as the dot in G1., is not a command the server
    // reads, so all of that word up to any comment is replaced.
    const command = trimmed.match(/^[A-Za-z]\d+(?=[\s;A-Za-z]|$)/)?.[0] ?? trimmed.match(/^[^\s;]*/)?.[0] ?? '';
    const rest = trimmed.slice(command.length).trimStart();
    const { comment, openQuote } = tokenizeArgumentSource(rest);
    // A string that is still open is kept exactly as typed, with no separator added inside it.
    if (openQuote) {
        const value = `${identifier} ${rest}`;
        return { value, caret: value.length };
    }
    const args = rest.slice(0, rest.length - comment.length).trimEnd();
    const head = args ? `${identifier} ${args} ` : `${identifier} `;
    return { value: `${head}${comment.trimEnd()}`, caret: head.length };
}

// Returns the new input text and the caret position, which is before any comment so a value can be typed next.
function applyArgumentCandidate(
    existingValue: string,
    argumentName: string,
    definition: GcodeArgumentDefinition
): { value: string; caret: number } {
    const trimmedStart = existingValue.trimStart();
    const commandMatch = trimmedStart.match(COMMAND_IDENTIFIER_PATTERN);
    // A flag such as the X in G28 X takes no value, so a space follows it and the popup offers the next argument
    // instead of the same one again. An argument that can take a value, even one that can also be a flag, is left
    // touching the caret so the value can be typed.
    const allowsValue = definition.Allowed_Kinds.some(kind => kind !== 'Non_Existent' && kind !== 'No_Value');
    const suffix = allowsValue ? '' : ' ';

    if (!commandMatch) {
        const value = `${argumentName}${suffix}`;
        return { value, caret: value.length };
    }

    const commandToken = commandMatch[1].toUpperCase();
    const { tokens, trailingToken, comment, openQuote } = tokenizeArgumentSource(commandMatch[2]);

    if (/^[A-Za-z]+$/.test(trailingToken)) {
        tokens[tokens.length - 1] = argumentName;
    } else {
        if (openQuote) {
            tokens[tokens.length - 1] += openQuote;
        }
        tokens.push(argumentName);
    }

    const value = `${commandToken} ${tokens.join(' ')}${suffix}`;
    return {
        value: comment ? `${value}${suffix ? '' : ' '}${comment}` : value,
        caret: value.length
    };
}
