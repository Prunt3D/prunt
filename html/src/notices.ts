import { t } from './localization.js';

// Messages about what an action did, shown in a corner of the page without blocking it. A modal alert() or confirm()
// would make every other control, the E-stop button included, unusable until it was dismissed. Information is
// announced politely and goes away by itself; an error is announced at once and stays until it is dismissed.
//
// A modal dialog makes the rest of the page inert: nothing behind it can be focused, and assistive technology does not
// see it, its live regions included. A notice raised while one is open, such as a failed E-stop from the dialog's own
// button, is therefore shown in that dialog, above its buttons. Notices still shown when the dialog closes move to the
// page, so that an error still stays until it is dismissed.

export type NoticeTone = 'info' | 'error';

const INFO_NOTICE_MS = 8000;
const MAX_NOTICES = 5;

type NoticeRegions = Record<NoticeTone, HTMLElement>;

const dialogRegions = new WeakMap<HTMLDialogElement, NoticeRegions>();

/** Give every dialog its notice regions now, as a live region added together with its content may not be announced. */
export function initNotices() {
    document.querySelectorAll('dialog').forEach(regionsOf);
}

/** Show Message until it is dismissed, or only for INFO_NOTICE_MS if it is information that need not persist. */
export function notify(message: string, tone: NoticeTone = 'info', persist = tone === 'error') {
    const regions = activeRegions();
    if (!regions) {
        console.warn(message);
        return;
    }

    const notice = document.createElement('div');
    notice.className = 'notice';
    notice.dataset.tone = tone;
    const text = document.createElement('p');
    text.textContent = message;
    const dismiss = document.createElement('button');
    dismiss.type = 'button';
    dismiss.className = 'notice-dismiss';
    dismiss.textContent = '×';
    dismiss.title = t('ui.notice.dismiss', 'Dismiss');
    dismiss.setAttribute('aria-label', dismiss.title);
    dismiss.addEventListener('click', () => notice.remove());
    notice.append(text, dismiss);
    show(regions[tone], notice);
    if (!persist) window.setTimeout(() => notice.remove(), INFO_NOTICE_MS);
}

function show(region: HTMLElement, notice: HTMLElement) {
    region.appendChild(notice);
    const shown = region.querySelectorAll('.notice');
    for (let i = 0; i < shown.length - MAX_NOTICES; i++) shown[i].remove();

    // The stack scrolls once it fills the space below the top bar. Bring the new notice into view within the stack
    // only, top first if it is taller than the stack, without scrolling anything else on the page.
    const stack = region.parentElement;
    if (stack) {
        const shownBox = notice.getBoundingClientRect();
        const stackBox = stack.getBoundingClientRect();
        stack.scrollTop += Math.min(shownBox.top - stackBox.top, Math.max(0, shownBox.bottom - stackBox.bottom));
    }
}

function activeRegions(): NoticeRegions | null {
    const dialog = frontModal();
    if (dialog) return regionsOf(dialog);
    const error = document.getElementById('notices-alert');
    const info = document.getElementById('notices-status');
    return error && info ? { error, info } : null;
}

// Only the modal dialog in front can hold focus, so it is the one that does. Focus is on the body instead after the
// focused element is removed, and then the last one open in document order is taken.
function frontModal(): HTMLDialogElement | null {
    const open = Array.from(document.querySelectorAll('dialog')).filter(dialog => dialog.matches(':modal'));
    return open.find(dialog => dialog.contains(document.activeElement)) ?? open[open.length - 1] ?? null;
}

function regionsOf(dialog: HTMLDialogElement): NoticeRegions {
    const existing = dialogRegions.get(dialog);
    if (existing) return existing;

    const container = document.createElement('div');
    container.className = 'modal-notices';
    const regions: NoticeRegions = { error: document.createElement('div'), info: document.createElement('div') };
    regions.error.setAttribute('role', 'alert');
    regions.info.setAttribute('role', 'status');
    container.append(regions.error, regions.info);
    const content = dialog.querySelector(':scope > .modal-content') ?? dialog;
    content.insertBefore(container, content.querySelector(':scope > .modal-footer'));
    dialogRegions.set(dialog, regions);

    // The page, or a dialog still open behind this one, takes over what the closed dialog would hide. Information
    // that does not persist keeps its timer, so it goes away when it would have anyway.
    dialog.addEventListener('close', () => {
        const target = activeRegions();
        if (!target) return;
        for (const tone of ['error', 'info'] as const) {
            for (const notice of Array.from(regions[tone].querySelectorAll<HTMLElement>(':scope > .notice'))) {
                show(target[tone], notice);
            }
        }
    });
    return regions;
}
