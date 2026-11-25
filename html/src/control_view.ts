import { listUploads, uploadFile, uploadUrl, runFile, restartServer, estimateFile, EstimateBusyError } from './api.js';
import { onLocaleChange, t } from './localization.js';
import { notify } from './notices.js';
import { formatDuration } from './status_view.js';
import { ServerException, wsClient } from './ws.js';

// The print-time estimate of the file that started last or was estimated last, from the status reporter. Each file
// row shows it while it is about that file.
let latestEstimate: Record<string, any> | null = null;
const estimateLines = new Map<string, HTMLElement>();

export function initControlView() {
    setupFileInput();
    setupServerActions();
    wsClient.on('tick', (msg: any) => {
        latestEstimate = msg?.Status_Values?.['Internal Status Reporter']?.['Print estimate'] ?? null;
        refreshEstimateLines();
    });
    onLocaleChange(() => {
        void refreshFileList();
    });
    refreshFileList();
}

function setupFileInput() {
    const dropZone = document.getElementById('drop-zone');
    const fileInput = document.getElementById('file-input') as HTMLInputElement;

    dropZone?.addEventListener('click', () => fileInput.click());

    dropZone?.addEventListener('dragover', (e) => {
        e.preventDefault();
        dropZone.classList.add('dragover');
    });

    dropZone?.addEventListener('dragleave', () => {
        dropZone.classList.remove('dragover');
    });

    dropZone?.addEventListener('drop', (e) => {
        e.preventDefault();
        dropZone.classList.remove('dragover');
        if (e.dataTransfer && e.dataTransfer.files.length > 0) {
            handleUpload(e.dataTransfer.files[0]);
        }
    });

    fileInput?.addEventListener('change', () => {
        const file = fileInput.files?.[0];
        // Clear the selection, or picking the same file again (to retry a failed upload, or after it changed on disk)
        // would not fire change and nothing would be uploaded.
        fileInput.value = '';
        if (file) {
            handleUpload(file);
        }
    });
}

// Uploads of the same name run one after another, in the order they were picked. The server keeps whichever upload
// of a name finishes last, so a slow earlier upload of a file could otherwise replace a newer one. The queue only
// waits for the PUT: once it has settled the server is done with that write, and the file list refresh that follows
// runs on its own, so a stalled list request cannot hold up the next upload.
const uploadQueues = new Map<string, Promise<void>>();

function handleUpload(file: File) {
    const queued = (uploadQueues.get(file.name) ?? Promise.resolve()).then(() => uploadNow(file));
    uploadQueues.set(file.name, queued);
    void queued.finally(() => {
        if (uploadQueues.get(file.name) === queued) uploadQueues.delete(file.name);
    });
}

async function uploadNow(file: File) {
    try {
        await uploadFile(file);
    } catch (e) {
        console.error(e);
        notify(t('ui.control.fileUploadFailed', 'Could not upload the file.'), 'error');
        return;
    }
    notify(t('ui.control.fileUploaded', 'File uploaded.'));
    void refreshFileList();
}

// Refreshes can overlap (one per upload, one per locale change), and a slow one may answer after a later one. Only the
// latest refresh may write the list, so an old listing never replaces a newer one.
let fileListGeneration = 0;

async function refreshFileList() {
    const fileListEl = document.getElementById('file-list');
    if (!fileListEl) return;

    const generation = ++fileListGeneration;
    fileListEl.replaceChildren(createMessageItem(t('ui.control.loadingFiles', 'Loading files…')));
    try {
        const files = await listUploads();
        if (generation !== fileListGeneration) return;
        fileListEl.replaceChildren();

        if (files.length === 0) {
            fileListEl.appendChild(createMessageItem(t('ui.control.noFiles', 'No files uploaded yet.')));
            return;
        }

        estimateLines.clear();
        files.forEach(filename => {
            const li = document.createElement('li');
            const info = document.createElement('div');
            info.className = 'file-info';
            const name = document.createElement('span');
            name.className = 'file-name';
            name.innerText = filename;
            const estimate = document.createElement('span');
            estimate.className = 'file-estimate';
            estimate.hidden = true;
            info.append(name, estimate);
            li.appendChild(info);
            estimateLines.set(filename, estimate);

            const actions = document.createElement('div');
            actions.className = 'file-actions';

            const btnRun = document.createElement('button');
            btnRun.className = 'btn btn-sm btn-primary';
            btnRun.innerText = t('ui.control.run', 'Run');
            actions.appendChild(btnRun);

            const btnEstimate = document.createElement('button');
            btnEstimate.className = 'btn btn-sm btn-secondary';
            btnEstimate.innerText = t('ui.control.estimate', 'Estimate');
            btnEstimate.title = t('ui.control.estimateHint', 'Estimate how long this file would take if started now, without moving the machine.');
            actions.appendChild(btnEstimate);

            const download = document.createElement('a');
            download.href = uploadUrl(filename);
            download.className = 'btn btn-sm btn-secondary';
            download.target = '_blank';
            download.rel = 'noopener noreferrer';
            download.innerText = t('ui.control.download', 'Download');
            actions.appendChild(download);

            li.appendChild(actions);

            btnRun.addEventListener('click', async () => {
                try {
                    await runFile(filename);
                    notify(t('ui.control.runningFile', 'Now running {filename}.', { filename }));
                } catch (e) {
                    console.error(e);
                    const reason = e instanceof Error ? e.message : String(e);
                    notify(t('ui.control.runFailed', 'Could not run the file: {reason}', { reason }), 'error');
                }
            });

            btnEstimate.addEventListener('click', async () => {
                try {
                    await estimateFile(filename);
                } catch (e) {
                    console.error(e);
                    if (e instanceof EstimateBusyError) {
                        notify(t('ui.control.estimateBusy', 'Cannot estimate a file while G-code is running or queued.'), 'error');
                    } else {
                        const reason = e instanceof Error ? e.message : String(e);
                        notify(t('ui.control.estimateFailed', 'Could not estimate the file: {reason}', { reason }), 'error');
                    }
                }
            });

            fileListEl.appendChild(li);
        });
        refreshEstimateLines();
    } catch (e) {
        console.error(e);
        if (generation !== fileListGeneration) return;
        fileListEl.replaceChildren(createMessageItem(t('ui.control.fileListError', 'Could not load the file list.')));
    }
}

function setupServerActions() {
    const btnRestart = document.getElementById('btn-restart-server') as HTMLButtonElement | null;
    const dialog = document.getElementById('restart-server-dialog') as HTMLDialogElement | null;

    if (btnRestart) {
        // Wait for the server's authoritative error state before allowing a restart.
        btnRestart.disabled = true;
        wsClient.on('serverException', (serverException: ServerException | null) => {
            btnRestart.disabled = serverException?.Fatal === true;
        });
    }

    // A restart ends whatever is running, so it asks first, in a dialog with its own E-stop button rather than with
    // confirm(), which would block the whole page.
    btnRestart?.addEventListener('click', () => {
        if (dialog && !dialog.open) dialog.showModal();
    });
    document.getElementById('btn-restart-server-keep')?.addEventListener('click', () => dialog?.close());
    document.getElementById('btn-restart-server-confirm')?.addEventListener('click', async () => {
        dialog?.close();
        try {
            await restartServer();
            notify(t('ui.control.restartSent', 'Restart request sent. The page will reload when the server is back.'));
        } catch (e) {
            console.error(e);
            notify(t('ui.control.restartFailed', 'Could not restart the server.'), 'error');
        }
    });
}

// Show the estimate under the row of the file it is about, and hide it everywhere else.
function refreshEstimateLines() {
    const estimate = latestEstimate;
    const file = typeof estimate?.['File name'] === 'string' ? (estimate['File name'] as string).replace(/^uploads\//, '') : '';
    const state = typeof estimate?.State === 'string' ? estimate.State : 'none';
    for (const [filename, line] of estimateLines) {
        const text = filename === file ? estimateText(state, estimate!) : '';
        if (line.textContent !== text) line.textContent = text;
        line.hidden = text === '';
        const tone = filename === file && estimate!['Problem line'] > 0 ? 'fault' : '';
        if ((line.dataset.tone ?? '') !== tone) line.dataset.tone = tone;
    }
}

function estimateText(state: string, estimate: Record<string, any>): string {
    const total = typeof estimate['Total time'] === 'number' ? estimate['Total time'] : NaN;
    if (state === 'estimating') {
        const percent = typeof estimate['Accounted for'] === 'number' ? Math.round(estimate['Accounted for']) : 0;
        return t('ui.control.estimating', 'Estimating… {time} so far ({percent} % processed)', { time: formatDuration(total), percent });
    }
    if (state === 'cancelled') return t('ui.control.estimateCancelled', 'Estimate cancelled');
    if (state !== 'estimated') return '';

    let text = t('ui.control.estimated', 'Estimated time: {time}', { time: formatDuration(total) });
    const waits = typeof estimate['Unknown waits'] === 'number' ? estimate['Unknown waits'] : 0;
    if (waits === 1) {
        text += t('ui.control.estimatedWaitSingle', ', plus 1 wait of unknown duration ({reasons})', { reasons: estimate.Waits ?? '' });
    } else if (waits > 1) {
        text += t('ui.control.estimatedWaits', ', plus {count} waits of unknown duration ({reasons})', { count: waits, reasons: estimate.Waits ?? '' });
    }
    const problemLine = typeof estimate['Problem line'] === 'number' ? estimate['Problem line'] : 0;
    if (problemLine > 0) {
        text += t('ui.control.estimatedProblem', '. Would stop at line {line}: {reason}', { line: problemLine, reason: estimate.Problem ?? '' });
    }
    return text;
}

function createMessageItem(message: string): HTMLLIElement {
    const item = document.createElement('li');
    item.innerText = message;
    return item;
}
