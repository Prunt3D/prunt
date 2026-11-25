import { listUploads, uploadFile, uploadUrl, runFile, restartServer, estimateFile, EstimateBusyError } from './api.js';
import { onLocaleChange, t } from './localization.js';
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
// of a name finishes last, so a slow earlier upload of a file could otherwise replace a newer one.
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
        await refreshFileList();
        alert(t('ui.control.fileUploaded', 'File uploaded successfully.'));
    } catch (e) {
        console.error(e);
        alert(t('ui.control.fileUploadFailed', 'Failed to upload file'));
    }
}

async function refreshFileList() {
    const fileListEl = document.getElementById('file-list');
    if (!fileListEl) return;

    fileListEl.replaceChildren(createMessageItem(t('ui.control.loadingFiles', 'Loading...')));
    try {
        const files = await listUploads();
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
            btnEstimate.title = t('ui.control.estimateHint', 'Estimate the print time as if the file started now, without running it.');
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
                    alert(t('ui.control.runningFile', 'Now running {filename}', { filename }));
                } catch (e) {
                    console.error(e);
                    alert(t('ui.control.runFailed', 'Failed to run file'));
                }
            });

            btnEstimate.addEventListener('click', async () => {
                try {
                    await estimateFile(filename);
                } catch (e) {
                    console.error(e);
                    alert(e instanceof EstimateBusyError
                        ? t('ui.control.estimateBusy', 'A file can only be estimated while no G-code is queued or running.')
                        : t('ui.control.estimateFailed', 'Failed to estimate file'));
                }
            });

            fileListEl.appendChild(li);
        });
        refreshEstimateLines();
    } catch (e) {
        console.error(e);
        fileListEl.replaceChildren(createMessageItem(t('ui.control.fileListError', 'Error loading file list.')));
    }
}

function setupServerActions() {
    const btnRestart = document.getElementById('btn-restart-server') as HTMLButtonElement | null;

    if (btnRestart) {
        // Wait for the server's authoritative error state before allowing a restart.
        btnRestart.disabled = true;
        wsClient.on('serverException', (serverException: ServerException | null) => {
            btnRestart.disabled = serverException?.Fatal === true;
        });
    }

    btnRestart?.addEventListener('click', async () => {
        if (confirm(t('ui.control.restartConfirm', 'Are you sure you want to restart the server?'))) {
            try {
                await restartServer();
                alert(t('ui.control.restartSent', 'Server restart command sent.'));
            } catch (e) {
                console.error(e);
                alert(t('ui.control.restartFailed', 'Failed to restart server.'));
            }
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
        return t('ui.control.estimating', 'Estimating: {time} so far, {percent} % of the file accounted for', { time: formatDuration(total), percent });
    }
    if (state === 'cancelled') return t('ui.control.estimateCancelled', 'Estimate cancelled');
    if (state !== 'estimated') return '';

    let text = t('ui.control.estimated', 'Estimated print time {time}', { time: formatDuration(total) });
    const waits = typeof estimate['Unknown waits'] === 'number' ? estimate['Unknown waits'] : 0;
    if (waits > 0) {
        text += t('ui.control.estimatedWaits', ', plus {count} waits of unknown length ({reasons})', { count: waits, reasons: estimate.Waits ?? '' });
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
