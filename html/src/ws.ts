export type ServerException = {
    Message: string;
    Fatal: boolean;
};

export type SmartPlugStatus = {
    Enabled: boolean;
    Host: string;
    Provider: string;
    Power: 'UNKNOWN' | 'OFF' | 'ON';
    Watchdog_Active: boolean;
    Watchdog_Seconds: number;
    Busy: boolean;
    Error: string;
};

export type GcodeCommandUpdate = {
    ID: string;
    Kind: 'Running' | 'Output' | 'Completed' | 'Cancelled' | 'Failed';
    Message?: string;
};

export type StartupState = 'Done' | 'Update_Running' | 'Update_Required' | 'Waiting';

export type AppEvent =
    'connected' | 'disconnected' | 'tick' | 'restarted' | 'log' | 'serverException' | 'gcodeCommand' | 'startup' | 'wizard';

export class PruntWebSocket {
    private ws: WebSocket | null = null;
    private listeners: Record<string, Function[]> = {};
    private shouldReconnect = true;
    private initialStartTime: string | null = null;

    constructor() { }

    on(event: AppEvent, callback: Function) {
        if (!this.listeners[event]) this.listeners[event] = [];
        this.listeners[event].push(callback);
    }

    emit(event: AppEvent, data?: any) {
        if (this.listeners[event]) {
            this.listeners[event].forEach(cb => cb(data));
        }
    }

    connect() {
        const protocol = window.location.protocol === 'https:' ? 'wss:' : 'ws:';
        const wsUrl = `${protocol}//${window.location.host}/websocket/everything`;

        this.ws = new WebSocket(wsUrl);

        this.ws.onopen = () => {
            console.log("WebSocket connected");
            this.emit('connected');
        };

        this.ws.onmessage = (event) => {
            try {
                const message = JSON.parse(event.data);

                if (message.Server_Start_Time) {
                    if (this.initialStartTime === null) {
                        this.initialStartTime = message.Server_Start_Time;
                    } else if (this.initialStartTime !== message.Server_Start_Time) {
                        this.emit('restarted', message);
                    }
                }

                if (message.Status_Values) {
                    this.emit('tick', message);
                }

                if (message.Log) {
                    this.emit('log', message.Log);
                }

                if (Object.prototype.hasOwnProperty.call(message, 'Server_Exception')) {
                    this.emit('serverException', message.Server_Exception);
                }

                if (typeof message.Startup === 'string') {
                    this.emit('startup', message.Startup);
                }

                if (message.Gcode_Command) {
                    this.emit('gcodeCommand', message.Gcode_Command);
                }

                if (message.Wizard) {
                    this.emit('wizard', message.Wizard);
                }

            } catch (err) {
                console.error("Failed to parse WS message", err);
            }
        };

        this.ws.onclose = () => {
            console.log("WebSocket disconnected");
            this.emit('disconnected');
            if (this.shouldReconnect) {
                setTimeout(() => this.connect(), 2000);
            }
        };

        this.ws.onerror = (err) => {
            console.error("WebSocket error", err);
        };
    }

    sendThrottle(intervalTicks: number) {
        if (this.ws && this.ws.readyState === WebSocket.OPEN) {
            this.ws.send(intervalTicks.toString());
        }
    }

    disconnect() {
        this.shouldReconnect = false;
        if (this.ws) this.ws.close();
    }
}

export const wsClient = new PruntWebSocket();

function isCommandEnd(update: GcodeCommandUpdate): boolean {
    return Boolean(update)
        && typeof update.ID === 'string'
        && (update.Kind === 'Completed' || update.Kind === 'Cancelled' || update.Kind === 'Failed');
}

// The final update of recently ended commands that nothing was waiting for yet. A command can end before the reply
// that carries its ID arrives.
const endedCommands = new Map<string, GcodeCommandUpdate>();
const ENDED_COMMANDS_KEPT = 64;
const commandWaiters = new Map<string, (update: GcodeCommandUpdate | null) => void>();

wsClient.on('gcodeCommand', (update: GcodeCommandUpdate) => {
    if (!isCommandEnd(update)) return;
    const waiter = commandWaiters.get(update.ID);
    if (waiter) {
        commandWaiters.delete(update.ID);
        waiter(update);
        return;
    }
    endedCommands.set(update.ID, update);
    if (endedCommands.size > ENDED_COMMANDS_KEPT) {
        const oldest = endedCommands.keys().next().value;
        if (oldest !== undefined) endedCommands.delete(oldest);
    }
});

// Updates sent while the socket is closed are lost, so nobody can say how a command that was waited for ended.
wsClient.on('disconnected', () => {
    const waiters = [...commandWaiters.values()];
    commandWaiters.clear();
    endedCommands.clear();
    waiters.forEach(waiter => waiter(null));
});

/** Wait for the final update, Completed, Cancelled or Failed, of the command with this ID. Resolves to null if the
 *  connection drops first, as the update may then never arrive. */
export function waitForCommandEnd(id: string): Promise<GcodeCommandUpdate | null> {
    const ended = endedCommands.get(id);
    if (ended) {
        endedCommands.delete(id);
        return Promise.resolve(ended);
    }
    return new Promise(resolve => {
        commandWaiters.get(id)?.(null);
        commandWaiters.set(id, resolve);
    });
}
