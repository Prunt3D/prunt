const API_BASE = '';

export async function fetchConfigSchema() {
    const res = await fetch(`${API_BASE}/config/schema`);
    if (!res.ok) throw new Error("Failed to fetch config schema");
    return await res.json();
}

/** The stored configuration together with its revision and the errors found in it, all taken at the same moment. */
export type StoredConfigResponse = {
    Values: any;
    /** Changes whenever the stored configuration changes, from any source. Send it back as "Base revision". */
    Revision: string;
    /** True when a patch was rejected because its "Base revision" was no longer stored. Nothing was applied. */
    Conflict: boolean;
    Errors: any[];
};

export async function fetchConfigValues(): Promise<StoredConfigResponse> {
    const res = await fetch(`${API_BASE}/config/values`);
    if (!res.ok) throw new Error("Failed to fetch config values");
    return await res.json();
}

export async function fetchGcodeSchema() {
    const res = await fetch(`${API_BASE}/gcode-schema`);
    if (!res.ok) throw new Error("Failed to fetch gcode schema");
    return await res.json();
}

/** Apply a patch. A 409 response still carries the stored configuration, with Conflict set. */
export async function patchConfigValues(values: any): Promise<StoredConfigResponse> {
    const res = await fetch(`${API_BASE}/config/values`, {
        method: "POST",
        headers: { "Content-Type": "application/json" },
        body: JSON.stringify(values)
    });
    if (!res.ok && res.status !== 409) throw new Error(`Failed to save config values (${res.status})`);
    return await res.json();
}

export async function fetchStatusSchema() {
    const res = await fetch(`${API_BASE}/status/schema`);
    if (!res.ok) throw new Error("Failed to fetch status schema");
    return await res.json();
}

export async function fetchStatusValues() {
    const res = await fetch(`${API_BASE}/status/values`);
    if (!res.ok) throw new Error("Failed to fetch status values");
    return await res.json();
}

// Machine Control
export async function pauseMachine() {
    const res = await fetch(`${API_BASE}/pause/pause`, { method: "POST" });
    if (!res.ok) throw new Error("Failed to pause");
}

export async function resumeMachine() {
    const res = await fetch(`${API_BASE}/pause/resume`, { method: "POST" });
    if (!res.ok) throw new Error("Failed to resume");
}

// Stop the machine at once, also while it is homing. The server replies as soon as it has told the hardware to stop,
// and then reports the stop as an error that stays until the server is restarted.
export async function emergencyStop() {
    const res = await fetch(`${API_BASE}/emergency-stop`, { method: "POST" });
    if (!res.ok) throw new Error((await res.text()) || `Emergency stop request failed (${res.status}).`);
}

// Discard the running file and all queued G-code. The server pauses the machine itself and replies once it has
// stopped and the hardware has run everything already sent to it, so this can take a few seconds.
export async function cancelMachine() {
    const res = await fetch(`${API_BASE}/cancel`, { method: "POST" });
    if (!res.ok) throw new Error((await res.text()) || `Cancel request failed (${res.status}).`);
}

// Run an uploaded file. Fails with the server's reason, such as another file still running or a file that can not be
// opened for reading.
export async function runFile(filename: string) {
    const res = await fetch(`${API_BASE}/run-file`, {
        method: "POST",
        body: filename
    });
    if (!res.ok) throw new Error((await res.text()) || `Run request failed (${res.status}).`);
}

// Estimate the print time of an uploaded file as if it started now. The result appears in the "Print estimate" status
// group. Fails with EstimateBusyError while G-code is queued or running, and otherwise with the server's reason, such
// as a file that can not be opened for reading.
export async function estimateFile(filename: string) {
    const res = await fetch(`${API_BASE}/estimate-file`, {
        method: "POST",
        body: filename
    });
    if (res.status === 409) throw new EstimateBusyError();
    if (!res.ok) throw new Error((await res.text()) || `Estimate request failed (${res.status}).`);
}

export class EstimateBusyError extends Error {
    constructor() {
        super("Cannot estimate a file while G-code is queued or running");
        this.name = "EstimateBusyError";
    }
}

export type GcodeCommandSubmission = {
    ID: string;
};

export async function runCommand(command: string): Promise<GcodeCommandSubmission> {
    const res = await fetch(`${API_BASE}/run-command`, {
        method: "POST",
        body: command
    });
    if (!res.ok) {
        const message = await res.text();
        throw new Error(message || "Failed to run command");
    }

    const result = await res.json() as Partial<GcodeCommandSubmission>;
    if (typeof result.ID !== 'string' || result.ID.length === 0) {
        throw new Error("Command response did not include an ID");
    }

    return { ID: result.ID };
}

// Machine control from the status page. Bodies are JSON in the units of the status values (mm, mm/s, °C, and scale
// factors where 1 is 100 %), and axes and heaters are named by their status keys, such as X_AXIS. There are two sorts
// of request.
//
// Jogging, homing and switching the motors off or on are only accepted while the machine is fully idle: no file is
// queued or running, nothing else is queued or running, and the machine is not paused, so such a request never waits
// behind earlier G-code, such as a heater wait, and runs long after it was sent. One runs as an interactive command
// does: the reply carries its command ID, and the 'gcodeCommand' updates for that ID say how it ends (see
// waitForCommandEnd in ws.ts).
//
// A heater target, the live feedrate and flow scales and continuing an M0 or M1 wait take effect at once, at any time,
// without being queued, and the reply says so. The live scales act on motion as the machine executes it, on top of M220 and M221, and move to a
// new value as fast as the Kinematics module's limits and Maximum pause overshoot allow, as a pause slows down. A
// change sent while one moves is taken up at once, or once a change of its rate has ended, and only the latest value
// sent counts. The live feedrate scale is at most 1 (100 %), as speeding up executed motion would exceed its planned
// acceleration. The live flow scale is at most the Kinematics module's Maximum live flow scale (from 1 to 2, reported
// as Live overrides / Maximum flow scale), as the extruder motors' step rate is planned with that much room. Above 1
// it takes the extruder over its configured limits in proportion.

/** The command ID of a queued request, or null for one that has already taken effect. */
async function postControl(path: string, body: object): Promise<string | null> {
    const res = await fetch(`${API_BASE}/control/${path}`, {
        method: "POST",
        headers: { "Content-Type": "application/json" },
        body: JSON.stringify(body)
    });
    if (!res.ok) {
        throw new Error((await res.text()) || `Control request failed (${res.status}).`);
    }

    const result = await res.json() as Partial<GcodeCommandSubmission> & { Applied?: boolean };
    if (result.Applied === true) return null;
    if (typeof result.ID !== 'string' || result.ID.length === 0) {
        throw new Error("Control response did not include an ID");
    }
    return result.ID;
}

/** Move one axis by Distance mm from where it is, at Feedrate mm/s, without changing the G-code modal state. */
export function jogAxis(axis: string, distance: number, feedrate: number): Promise<string | null> {
    return postControl("jog", { Axis: axis, Distance: distance, Feedrate: feedrate });
}

/** Home the given axes, or every homing axis when the list is empty. */
export function homeAxes(axes: string[]): Promise<string | null> {
    return postControl("home", { Axes: axes });
}

/** Disable every configured motor, which leaves the axes they affect unhomed. */
export function disableMotors(): Promise<string | null> {
    return postControl("motors-off", {});
}

/** Enable every configured motor. */
export function enableMotors(): Promise<string | null> {
    return postControl("motors-on", {});
}

/** Set a heater's target temperature by its configured name, at once. A target of 0 turns the heater off. */
export function setHeaterTarget(heater: string, target: number): Promise<string | null> {
    return postControl("heater-target", { Heater: heater, Target: target });
}

/** Set the live feedrate scale, at most 1. */
export function setFeedrateScale(scale: number): Promise<string | null> {
    return postControl("feedrate-scale", { Scale: scale });
}

/** Set the live flow scale, at most the configured Maximum live flow scale. */
export function setFlowScale(scale: number): Promise<string | null> {
    return postControl("flow-scale", { Scale: scale });
}

/** End the M0 or M1 wait numbered wait, the Dwell module's User wait / Number while User wait / Waiting is true. The
 *  server refuses a wait that is no longer running, so a click meant for one that has just ended, at its time limit,
 *  can not continue the next one. */
export function continueUserWait(wait: number): Promise<string | null> {
    return postControl("continue", { Wait: wait });
}

export async function restartServer() {
    const res = await fetch(`${API_BASE}/reload-server`, { method: "POST" });
    if (!res.ok) throw new Error("Failed to restart server");
}

export async function allowFirmwareUpdate() {
    const res = await fetch(`${API_BASE}/allow-firmware-update`, { method: "POST" });
    if (!res.ok) throw new Error("Failed to allow firmware update");
}

// File Management
// Kept out of the HTTP cache: a listing must be fresh after an upload, and Chrome holds a request back while another
// request for the same cached URL is open, so one stalled listing would hold up the next for 20 seconds.
export async function listUploads(): Promise<string[]> {
    const res = await fetch(`${API_BASE}/uploads/`, { cache: 'no-store' });
    if (!res.ok) throw new Error("Failed to fetch uploads list");
    return await res.json();
}

// The file name must be a single encoded path component. Left raw, '#' and '?' cut the path short and '%' gets
// decoded by the server, so the request could name, and overwrite, a different file.
export function uploadUrl(filename: string): string {
    return `${API_BASE}/uploads/${encodeURIComponent(filename)}`;
}

export async function uploadFile(file: File) {
    const res = await fetch(uploadUrl(file.name), {
        method: "PUT",
        body: file
    });
    if (!res.ok) throw new Error("Failed to upload file");
}

// An accepted smart plug request: a status whose count named by counter has reached number shows this request rather
// than one accepted before it.
export type SmartPlugRequest = { counter: 'Accepted_Requests' | 'Served_Power_Offs'; number: number };

// Resolves to the accepted request. The smart plug status counts Accepted_Requests up to its number when it accepts
// the request. A power-off is held instead until a safe shutdown has finished, and the status counts Served_Power_Offs
// up to its number only once the shutdown has submitted the power-off, whatever other clients request meanwhile.
export async function switchSmartPlug(enabled: boolean): Promise<SmartPlugRequest> {
    const res = await fetch(`${API_BASE}/smart-plug/${enabled ? 'on' : 'off'}`, {
        method: 'POST',
        signal: AbortSignal.timeout(5000)
    });
    if (!res.ok) throw new Error(await res.text());
    const result = await res.json() as { Request?: unknown; Held_Power_Off?: unknown };
    if (typeof result.Request === 'number') return { counter: 'Accepted_Requests', number: result.Request };
    if (typeof result.Held_Power_Off === 'number') {
        return { counter: 'Served_Power_Offs', number: result.Held_Power_Off };
    }
    throw new Error('The server accepted the request but did not number it');
}

// Setup wizards. The server runs one wizard at a time and every tab shows its current step; any tab may answer it.

export type WizardParameter = { Name: string; Label: string; Options: string[] };

export type WizardDeclaration = {
    ID: string;
    Title: string;
    Description: string;
    Parameters: WizardParameter[];
    // Configuration fields the wizard sets, as config page paths starting with the module name. "{Name}" matches any
    // segment and gives parameter Name its value.
    Config_Links: string[][];
    Available: boolean;
    Unavailable_Reason: string;
};

// Prunt.Wizards.Wizard_Widget. ID names an input's value in an answer and a plot's data; Label is the caption shown with
// the widget, a plot's or table's title. Either may be empty.
export type WizardWidget = { ID: string; Label: string } & (
    | { Kind: 'Text'; Markup: string }
    | { Kind: 'Readout'; Unit: string; Value: string }
    | { Kind: 'Number_Input'; Unit: string; Minimum: number | null; Maximum: number | null; Default: number | null }
    | { Kind: 'Choice'; Options: string[]; Default_Index: number }
    | { Kind: 'Jog'; Unit: string; Steps: (number | null)[] }
    | {
        Kind: 'Plot';
        X_Label: string;
        X_Unit: string;
        Y_Label: string;
        Y_Unit: string;
        Series: string[];
        Lines: { Label: string; Value: number | null }[];
    }
    | { Kind: 'Table'; Columns: string[]; Rows: string[][] }
);

export type WizardWidgetKind = WizardWidget['Kind'];

export type WizardAction = { ID: string; Label: string; Style: 'Primary' | 'Secondary' | 'Danger' };

export type WizardStep = { ID: string; Title: string; Text: string; Widgets: WizardWidget[]; Actions: WizardAction[] };

export type WizardPhase = 'NO_RUN' | 'STARTING' | 'WAITING_FOR_ANSWER' | 'WORKING' | 'FINISHED' | 'FAILED' | 'CANCELLED';

export type WizardState = {
    Run: string;
    Wizard: string;
    Title: string;
    Parameters: Record<string, string>;
    Phase: WizardPhase;
    Sequence: string;
    Step: WizardStep;
    // Each plot's series, each an array of [x, y] points.
    Plots: Record<string, (number | null)[][][]>;
    Message: string;
};

export function wizardIsActive(state: WizardState | null): boolean {
    return !!state && ['STARTING', 'WAITING_FOR_ANSWER', 'WORKING'].includes(state.Phase);
}

export async function getWizardList(): Promise<WizardDeclaration[]> {
    const res = await fetch(`${API_BASE}/wizard/list`);
    if (!res.ok) throw new Error(`Failed to fetch setup wizards (${res.status}).`);
    return await res.json() as WizardDeclaration[];
}

export async function getWizardState(): Promise<WizardState> {
    const res = await fetch(`${API_BASE}/wizard/state`);
    if (!res.ok) throw new Error(`Failed to fetch the setup wizard state (${res.status}).`);
    return await res.json() as WizardState;
}

async function postWizard(action: string, body: object): Promise<any> {
    const res = await fetch(`${API_BASE}/wizard/${action}`, {
        method: "POST",
        headers: { "Content-Type": "application/json" },
        body: JSON.stringify(body)
    });
    if (!res.ok) {
        throw new Error((await res.text()) || `Setup wizard request failed (${res.status}).`);
    }
    return await res.json();
}

export function startWizard(wizard: string, parameters: Record<string, string>): Promise<{ Run: string }> {
    return postWizard("start", { Wizard: wizard, Parameters: parameters });
}

export function answerWizard(
    run: string, sequence: string, action: string, values: Record<string, number | string | boolean>
): Promise<void> {
    return postWizard("answer", { Run: run, Sequence: sequence, Action: action, Values: values });
}

export function cancelWizard(run: string): Promise<void> {
    return postWizard("cancel", { Run: run });
}

export function dismissWizard(run: string): Promise<void> {
    return postWizard("dismiss", { Run: run });
}
