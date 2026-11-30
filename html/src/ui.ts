import { ServerException, StartupState, wsClient } from './ws.js';
import { allowFirmwareUpdate, cancelMachine, continueUserWait, emergencyStop, pauseMachine, resumeMachine } from './api.js';
import { initConfigView } from './config_view.js';
import { initStatusView } from './status_view.js';
import { initControlView } from './control_view.js';
import { initGcodeEntryView } from './gcode_entry_view.js';
import { initGcodeExplorerView } from './gcode_explorer_view.js';
import { initSmartPlug } from './smart_plugs.js';
import { initLogView } from './log_view.js';
import { initSetupView } from './setup_view.js';
import { getActiveLocale, initLocalization, onLocaleChange, setTranslatedText, t } from './localization.js';
import { initNotices, notify } from './notices.js';
import { activateView, setNavigationOpen } from './navigation.js';

export async function initUI() {
    initNotices();
    await initLocalization();

    setupNavigation();
    setupGlobalControls();
    initSmartPlug();
    setupUpdatePrompt();

    // Initialize individual views
    initConfigView();
    initStatusView();
    initControlView();
    initSetupView();
    initGcodeEntryView();
    initGcodeExplorerView();
    initLogView();

    setupTheme();

    // Connect WebSocket
    wsClient.on('connected', () => setConnectionStatus(true));
    wsClient.on('disconnected', () => setConnectionStatus(false));

    wsClient.on('restarted', () => {
        // Reload page if server restarted
        window.location.reload();
    });

    wsClient.on('serverException', (serverException: ServerException | null) => {
        updateServerExceptionBanner(serverException);
    });
    setupPauseWaitBanner();
    setupUserWaitBanner();

    wsClient.connect();
}

// The indicator's translation key follows the connection state, so a locale change (including one whose bundle is
// still loading when the state changes) shows the current state rather than the Disconnected text from the markup.
function setConnectionStatus(connected: boolean) {
    const statusEl = document.getElementById('connection-status');
    if (!statusEl) return;
    statusEl.className = `status-indicator ${connected ? 'connected' : 'disconnected'}`;
    if (connected) {
        setTranslatedText(statusEl, 'ui.connection.connected', 'Connected');
    } else {
        setTranslatedText(statusEl, 'ui.connection.disconnected', 'Disconnected');
    }
}

function setupUpdatePrompt() {
    const dialog = document.getElementById('firmware-update-dialog') as HTMLDialogElement | null;
    const title = document.getElementById('firmware-update-title');
    const message = document.getElementById('firmware-update-message');
    const allowButton = document.getElementById('btn-allow-firmware-update') as HTMLButtonElement | null;
    if (!dialog || !title || !message || !allowButton) return;

    let startupState: StartupState = 'Waiting';

    const render = () => {
        switch (startupState) {
            case 'Update_Required':
                title.textContent = t('ui.update.requiredTitle', 'Firmware update required');
                message.textContent = t(
                    'ui.update.requiredMessage',
                    'The board firmware needs to be updated before Prunt can start. Click Update firmware when you are ready to begin.'
                );
                allowButton.textContent = t('ui.update.allow', 'Update firmware');
                allowButton.hidden = false;
                allowButton.disabled = false;
                if (!dialog.open) dialog.showModal();
                break;

            case 'Update_Running':
                title.textContent = t('ui.update.runningTitle', 'Updating firmware');
                message.textContent = t(
                    'ui.update.runningMessage',
                    'Updating the board firmware… Please wait for it to finish.'
                );
                allowButton.hidden = true;
                allowButton.disabled = true;
                if (!dialog.open) dialog.showModal();
                break;

            case 'Done':
            case 'Waiting':
                if (dialog.open) dialog.close();
                break;
        }
    };

    dialog.addEventListener('cancel', event => event.preventDefault());
    allowButton.addEventListener('click', async () => {
        allowButton.disabled = true;
        try {
            await allowFirmwareUpdate();
            startupState = 'Update_Running';
            render();
        } catch (error) {
            console.error(error);
            allowButton.disabled = false;
            notify(t('ui.update.allowFailed', 'Could not start the firmware update.'), 'error');
        }
    });

    wsClient.on('startup', (state: StartupState) => {
        if (!['Done', 'Update_Running', 'Update_Required', 'Waiting'].includes(state)) return;
        startupState = state;
        render();
    });
    onLocaleChange(render);
}

// A pause requested while the machine resumes from a pause waits for the resume to finish, a reheat included, as the
// modules that planned the resume can not take part of it back. The machine then pauses again where it paused. The
// banner says so while it waits, so that the machine carrying on after Pause is pressed is no surprise.
function setupPauseWaitBanner() {
    const banner = document.getElementById('pause-wait-banner');
    if (!banner) return;
    wsClient.on('tick', (msg: any) => {
        if (!msg.Status_Values) return;
        banner.hidden =
            msg.Status_Values['Internal Status Reporter']?.['Print status']?.['Pause waits for resume'] !== true;
    });
    wsClient.on('disconnected', () => {
        banner.hidden = true;
    });
}

// M0 and M1 stop the machine until the user continues from this banner, which shows on every view, or until the wait's
// time limit passes. The request names the wait's number, so a click meant for a wait that has just timed out is
// refused rather than continuing the next one. A pause requested meanwhile takes effect once the wait ends.
function setupUserWaitBanner() {
    const banner = document.getElementById('user-wait-banner');
    const title = document.getElementById('user-wait-banner-title');
    const button = document.getElementById('btn-user-wait-continue') as HTMLButtonElement | null;
    if (!banner || !title || !button) return;

    let waiting = false;
    let wait = 0;
    let limit = 0;
    let sentFor = 0;
    // The wait that a continue was last sent for, so that the button stays disabled until that wait has ended.

    const formatSeconds = (seconds: number) => {
        try {
            return seconds.toLocaleString(getActiveLocale(), { maximumFractionDigits: 3 });
        } catch {
            return seconds.toLocaleString(undefined, { maximumFractionDigits: 3 });
        }
    };

    const render = () => {
        banner.hidden = !waiting;
        if (!waiting) return;
        title.textContent = limit > 0
            ? t('ui.userWait.timedMessage', 'The G-code is waiting for you to continue. It continues by itself {limit} s after it started.', { limit: formatSeconds(limit) })
            : t('ui.userWait.message', 'The G-code is waiting for you to continue.');
        button.disabled = sentFor === wait;
    };

    button.addEventListener('click', async () => {
        if (!waiting || sentFor === wait) return;
        const target = wait;
        sentFor = target;
        render();
        try {
            await continueUserWait(target);
        } catch (e) {
            console.error(e);
            if (sentFor === target) sentFor = 0;
            render();
            const reason = e instanceof Error ? e.message : String(e);
            notify(t('ui.userWait.continueFailed', 'Could not continue: {reason}', { reason }), 'error');
        }
    });

    wsClient.on('tick', (msg: any) => {
        if (!msg.Status_Values) return;
        const group = msg.Status_Values['Dwell']?.['User wait'];
        waiting = group?.['Waiting'] === true && typeof group?.['Number'] === 'number';
        wait = waiting ? group['Number'] : 0;
        limit = waiting && typeof group['Time limit'] === 'number' ? group['Time limit'] : 0;
        render();
    });
    wsClient.on('disconnected', () => {
        waiting = false;
        render();
    });
    onLocaleChange(render);
}

function updateServerExceptionBanner(serverException: ServerException | null) {
    const banner = document.getElementById('server-exception-banner');
    const title = document.getElementById('server-exception-title');
    const message = document.getElementById('server-exception-message');
    if (!banner || !title || !message) return;

    if (!serverException || typeof serverException.Message !== 'string' || serverException.Message.length === 0) {
        banner.hidden = true;
        message.textContent = '';
        return;
    }

    const isFatal = serverException.Fatal === true;
    banner.classList.toggle('fatal', isFatal);
    setTranslatedText(
        title,
        isFatal ? 'ui.serverException.fatalTitle' : 'ui.serverException.title',
        isFatal ? 'Fatal server error' : 'Server error'
    );
    message.textContent = serverException.Message;
    banner.hidden = false;
}

function setupNavigation() {
    const toggle = document.getElementById('btn-toggle-navigation');
    const closeNavigation = () => {
        setNavigationOpen(false);
        toggle?.focus({ preventScroll: true });
    };
    toggle?.addEventListener('click', () => {
        setNavigationOpen(toggle.getAttribute('aria-expanded') !== 'true');
    });
    document.getElementById('navigation-backdrop')?.addEventListener('click', closeNavigation);
    document.addEventListener('keydown', event => {
        if (event.key === 'Escape' && toggle?.getAttribute('aria-expanded') === 'true') {
            closeNavigation();
        }
    });
    window.matchMedia('(max-width: 720px)').addEventListener('change', () => {
        const sidebar = document.getElementById('primary-navigation');
        const focusedInSidebar = sidebar?.contains(document.activeElement);
        setNavigationOpen(false);
        if (sidebar?.inert && focusedInSidebar) toggle?.focus({ preventScroll: true });
    });
    setNavigationOpen(false);
    const navItems = document.querySelectorAll('.nav-item');

    navItems.forEach(item => {
        item.addEventListener('click', () => {
            const targetId = item.getAttribute('data-target');
            if (targetId) {
                activateView(targetId);
            }
        });
    });
}

function setupGlobalControls() {
    const btnPause = document.getElementById('btn-pause');
    const btnResume = document.getElementById('btn-resume');

    btnPause?.addEventListener('click', async () => {
        try {
            await pauseMachine();
            console.log("Machine paused");
        } catch (e) {
            console.error(e);
            notify(t('ui.global.pauseFailed', 'Could not pause the machine.'), 'error');
        }
    });

    btnResume?.addEventListener('click', async () => {
        try {
            await resumeMachine();
            console.log("Machine resumed");
        } catch (e) {
            console.error(e);
            notify(t('ui.global.resumeFailed', 'Could not resume the machine.'), 'error');
        }
    });

    setupEmergencyStopControl();
    setupCancelControl();
}

// The emergency stop acts on the first click, as asking first would delay it, and is never disabled: pressing it again
// does no harm. The server's error banner then says what the hardware did and stays until the server is restarted.
// A modal dialog makes the rest of the page unusable, the top bar's button included, so the dialogs that can be open
// while the machine moves have an E-stop button of their own.
function setupEmergencyStopControl() {
    for (const btnStop of Array.from(document.querySelectorAll<HTMLButtonElement>('.btn-emergency-stop'))) {
        btnStop.addEventListener('click', async () => {
            try {
                await emergencyStop();
            } catch (e) {
                console.error(e);
                const reason = e instanceof Error ? e.message : String(e);
                notify(t('ui.global.emergencyStopFailed', 'Emergency stop failed: {reason}', { reason }), 'error');
            }
        });
    }
}

// Cancelling discards work that can not be resumed, so it asks first. The dialog's own buttons say what each does,
// unlike confirm(), whose Cancel button would mean "do not cancel".
function setupCancelControl() {
    const btnCancel = document.getElementById('btn-cancel') as HTMLButtonElement | null;
    const dialog = document.getElementById('cancel-gcode-dialog') as HTMLDialogElement | null;
    const btnKeep = document.getElementById('btn-cancel-gcode-keep');
    const btnConfirm = document.getElementById('btn-cancel-gcode-confirm');
    if (!btnCancel || !dialog || !btnKeep || !btnConfirm) return;

    btnCancel.addEventListener('click', () => {
        if (!dialog.open) dialog.showModal();
    });
    btnKeep.addEventListener('click', () => dialog.close());

    btnConfirm.addEventListener('click', async () => {
        dialog.close();
        // The reply only comes once the machine has stopped, so show that the request is still going.
        btnCancel.disabled = true;
        setTranslatedText(btnCancel, 'ui.global.cancelling', 'Cancelling…');
        try {
            await cancelMachine();
        } catch (e) {
            console.error(e);
            const reason = e instanceof Error ? e.message : String(e);
            notify(t('ui.global.cancelFailed', 'Could not cancel G-code: {reason}', { reason }), 'error');
        } finally {
            setTranslatedText(btnCancel, 'ui.global.cancel', 'Cancel');
            btnCancel.disabled = false;
        }
    });
}

const THEME_STORAGE_KEY = 'prunt-theme';

// Browsers can deny site storage, and then any access to localStorage throws. The theme then falls back to auto
// and a choice lasts for this page only, rather than the error aborting initUI before the WebSocket connects.
function getStoredThemePreference(): string {
    try {
        return localStorage.getItem(THEME_STORAGE_KEY) || 'auto';
    } catch {
        return 'auto';
    }
}

function setStoredThemePreference(theme: string) {
    try {
        localStorage.setItem(THEME_STORAGE_KEY, theme);
    } catch {
        // Ignore storage failures.
    }
}

function setupTheme() {
    const themeSelect = document.getElementById('theme-select') as HTMLSelectElement | null;
    if (!themeSelect) return;

    const savedTheme = getStoredThemePreference();
    themeSelect.value = savedTheme;

    const applyTheme = (theme: string) => {
        if (theme === 'auto') {
            const prefersLight = window.matchMedia('(prefers-color-scheme: light)').matches;
            document.documentElement.setAttribute('data-theme', prefersLight ? 'light' : 'dark');
        } else {
            document.documentElement.setAttribute('data-theme', theme);
        }
    };

    applyTheme(savedTheme);

    themeSelect.addEventListener('change', () => {
        const theme = themeSelect.value;
        setStoredThemePreference(theme);
        applyTheme(theme);
    });

    // Follow the selection shown on this page, which is the theme applied here, so a system change still applies
    // when storage is unavailable.
    window.matchMedia('(prefers-color-scheme: light)').addEventListener('change', () => {
        if (themeSelect.value === 'auto') {
            applyTheme('auto');
        }
    });
}
