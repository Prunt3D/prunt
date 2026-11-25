import { SmartPlugRequest, switchSmartPlug } from './api.js';
import { onLocaleChange, t } from './localization.js';
import { SmartPlugStatus, wsClient } from './ws.js';

// The server accepts a switch request by queueing it. A request to switch off while Prunt is running is held until a
// safe shutdown has finished, and reaches the plug only then. Stop waiting for a tick that shows the request after
// this long, so that the controls cannot stay disabled.
const PENDING_TIMEOUT_MS = 10000;

// Accepted_Requests and Served_Power_Offs count modulo 2 ** 31.
const REQUEST_COUNT_MODULUS = 2 ** 31;

type PendingSwitch = {
    // The request from the response, once it has arrived. The server sends the response once it has queued the
    // request, so ticks built before then can arrive after it and still show the state before the request. Another
    // client's request can also change the counts, so only a tick whose count has reached this number shows it.
    accepted?: SmartPlugRequest;
    timer?: number;
};

// Whether count, from a tick, is request or a later one.
function countHasReached(count: number, request: number): boolean {
    const ahead = ((count - request) % REQUEST_COUNT_MODULUS + REQUEST_COUNT_MODULUS) % REQUEST_COUNT_MODULUS;
    return ahead < REQUEST_COUNT_MODULUS / 2;
}

export function initSmartPlug() {
    const section = document.getElementById('smart-plug');
    const state = document.getElementById('smart-plug-state');
    const error = document.getElementById('smart-plug-error');
    const on = document.getElementById('btn-smart-plug-on') as HTMLButtonElement | null;
    const off = document.getElementById('btn-smart-plug-off') as HTMLButtonElement | null;
    if (!section || !state || !error || !on || !off) return;

    let status: SmartPlugStatus | undefined;
    let connected = false;
    let pending: PendingSwitch | undefined;

    const render = () => {
        section.hidden = !connected || !status?.Enabled;
        on.disabled = !connected || !!pending || !status?.Enabled || status.Busy || status.Watchdog_Active;
        off.disabled = !connected || !!pending || !status?.Enabled;
        const power = status?.Power === 'ON' && status.Watchdog_Active
            ? t('ui.smartPlugs.armed', 'On · watchdog active')
            : status?.Power === 'ON' ? t('ui.smartPlugs.unarmed', 'On · watchdog inactive')
            : status?.Power === 'OFF' ? t('ui.smartPlugs.off', 'Off')
            : t('ui.smartPlugs.unknown', 'Unknown');
        // An error such as an expired watchdog lease stays until the next switch, even once a poll has confirmed the
        // power state, so show the state beside it: the relay may have been switched on outside Prunt meanwhile.
        state.textContent = pending || status?.Busy ? t('ui.smartPlugs.switching', 'Switching…')
            : status?.Error ? `${power} · ${status.Error}`
            : power;
        state.title = status ? `${status.Provider}: ${status.Host} · ${status.Watchdog_Seconds}s` : '';
    };

    const finishPending = () => {
        if (pending?.timer !== undefined) window.clearTimeout(pending.timer);
        pending = undefined;
    };

    const settlePending = () => {
        const accepted = pending?.accepted;
        if (accepted === undefined || status === undefined) return;
        if (countHasReached(status[accepted.counter], accepted.number)) finishPending();
    };

    const switchPlug = async (enabled: boolean) => {
        if (!connected || pending || !status?.Enabled) return;
        const request: PendingSwitch = {};
        pending = request;
        error.hidden = true;
        render();
        try {
            request.accepted = await switchSmartPlug(enabled);
        } catch (cause) {
            if (pending !== request) return;
            finishPending();
            error.textContent = `${t('ui.smartPlugs.switchFailed', 'Could not switch the smart plug')}: ${String(cause)}`;
            error.hidden = false;
            render();
            return;
        }
        if (pending !== request) return;
        request.timer = window.setTimeout(() => {
            if (pending !== request) return;
            finishPending();
            render();
        }, PENDING_TIMEOUT_MS);
        settlePending();
        render();
    };

    on.addEventListener('click', () => { void switchPlug(true); });
    off.addEventListener('click', () => { void switchPlug(false); });
    wsClient.on('connected', () => {
        connected = true;
        render();
    });
    wsClient.on('tick', (message: { Smart_Plug?: SmartPlugStatus }) => {
        if (!connected) return;
        status = message.Smart_Plug;
        settlePending();
        render();
    });
    wsClient.on('disconnected', () => {
        connected = false;
        status = undefined;
        finishPending();
        error.hidden = true;
        render();
    });
    onLocaleChange(render);
    render();
}
