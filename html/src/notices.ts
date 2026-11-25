import { t } from './localization.js';

// Messages about what an action did, shown in a corner of the page without blocking it. A modal alert() or confirm()
// would make every other control, the E-stop button included, unusable until it was dismissed. Information is
// announced politely and goes away by itself; an error is announced at once and stays until it is dismissed.

export type NoticeTone = 'info' | 'error';

const INFO_NOTICE_MS = 8000;
const MAX_NOTICES = 5;

/** Show Message until it is dismissed, or only for INFO_NOTICE_MS if it is information that need not persist. */
export function notify(message: string, tone: NoticeTone = 'info', persist = tone === 'error') {
    const region = document.getElementById(tone === 'error' ? 'notices-alert' : 'notices-status');
    if (!region) {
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
    region.appendChild(notice);
    if (!persist) window.setTimeout(() => notice.remove(), INFO_NOTICE_MS);

    const shown = region.querySelectorAll('.notice');
    for (let i = 0; i < shown.length - MAX_NOTICES; i++) shown[i].remove();
}
