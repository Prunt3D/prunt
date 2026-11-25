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
    // Switch requests the server has accepted, wrapping. A tick with a different count from an earlier one was built
    // after the server accepted another request, so it shows that request as Busy or shows its result.
    Accepted_Requests: number;
    // The number of the last power-off held for a safe shutdown when the shutdown submitted a power-off, wrapping.
    // Other requests leave it alone, so a tick whose count has not reached a held power-off still shows it as held.
    Served_Power_Offs: number;
};

export type GcodeCommandUpdate = {
    ID: string;
    Kind: 'Running' | 'Output' | 'Completed' | 'Cancelled' | 'Failed';
    Message?: string;
};

export type StartupState = 'Done' | 'Update_Running' | 'Update_Required' | 'Waiting';

export type AppEvent =
    'connected' | 'disconnected' | 'tick' | 'restarted' | 'serverChanged' | 'log' | 'serverException' | 'gcodeCommand'
    | 'startup' | 'wizard';

// The server sends a status tick once every speed divisor status periods. A new connection starts at the server's
// default divisor (WebSocket_Open in prunt-web_server.adb), and sendThrottle changes it.
const SERVER_STATUS_PERIOD_MS = 50;
const DEFAULT_SPEED_DIVISOR = 20;

// The connection is taken as lost once the server has sent nothing for this many ticks, or for SILENCE_MIN_MS if that
// is longer. The browser only closes the socket itself once TCP gives up, which takes minutes when the host vanishes
// without closing the connection and never happens when the server stops sending while TCP stays up.
const SILENCE_TICKS = 5;
const SILENCE_MIN_MS = 5000;
// A new socket is given up on if nothing, not even the server's greeting, has arrived this long after it was created.
// Otherwise an attempt to reach a host that drops packets lasts until the browser's own connect timeout.
const CONNECT_TIMEOUT_MS = 10000;
const WATCHDOG_CHECK_MS = 1000;
// A check this late means the page was frozen, asleep, busy or had its timers throttled. Messages that arrived
// meanwhile may still be queued behind the check, so that time is not silence from the server.
const WATCHDOG_STALL_MS = 3 * WATCHDOG_CHECK_MS;
const RECONNECT_DELAY_MS = 2000;

export class PruntWebSocket {
    private ws: WebSocket | null = null;
    private listeners: Record<string, Function[]> = {};
    private shouldReconnect = true;
    private initialStartTime: string | null = null;
    // The latest server instance heard from, named by the start time it sends, and the connections it greeted: those
    // numbered from latestServerFrom to latestServerTo. An instance never follows a newer one, so a connection opened
    // between two that it greeted was opened to it too.
    private latestStartTime: string | null = null;
    private latestServerFrom = 1;
    private latestServerTo = 0;
    private connectionsOpened = 0;
    private openConnection: number | null = null;
    private reconnectTimer: number | undefined;
    private watchdogTimer: number | undefined;
    // Whether the current socket has received anything. 'connected' is only emitted then, as an open socket that the
    // server sends nothing on shows no more of the printer than a closed one.
    private heard = false;
    private lastTrafficAt = 0;
    private lastCheckAt = 0;
    // Whether a late check has already excused the silence since anything last arrived.
    private stallExcused = false;
    private speedDivisor = DEFAULT_SPEED_DIVISOR;

    constructor() { }

    /** A number for the connection that is open now, or null while none is. While it stays the same, every message
     *  the server sends to this page arrives: the server starts sending to a socket before the browser sees it open,
     *  and closes a socket rather than skip a message it could not send or queue. The only exceptions are log
     *  messages and command output that came faster than the server could send them, which it replaces with a log
     *  line or command output saying how many it dropped, and wizard states, of which the newest always arrives.
     *  Messages sent while no connection is open are never replayed. */
    currentConnection(): number | null {
        return this.openConnection;
    }

    /** Whether this connection, a currentConnection() result, is known to have been opened to the latest server
     *  instance heard from: that instance greeted it, or greeted connections on both sides of it. 'serverChanged' is
     *  emitted when another instance is heard from. */
    openedToLatestServer(connection: number | null): boolean {
        return connection !== null && this.latestServerFrom <= connection && connection <= this.latestServerTo;
    }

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

        const socket = new WebSocket(wsUrl);
        this.ws = socket;
        this.heard = false;
        this.speedDivisor = DEFAULT_SPEED_DIVISOR;
        this.lastTrafficAt = this.lastCheckAt = performance.now();
        this.stallExcused = false;
        this.watchdogTimer = window.setInterval(() => this.checkTraffic(socket), WATCHDOG_CHECK_MS);

        // The handlers ignore a socket that has been given up on, as one the watchdog closed may still deliver
        // messages or report its closing long after its replacement was created.
        socket.onopen = () => {
            if (this.ws !== socket) return;
            console.log("WebSocket opened");
            this.openConnection = ++this.connectionsOpened;
        };

        socket.onmessage = (event) => {
            if (this.ws !== socket) return;
            this.lastTrafficAt = performance.now();
            this.stallExcused = false;
            if (!this.heard) {
                this.heard = true;
                console.log("WebSocket connected");
                this.emit('connected');
            }

            try {
                const message = JSON.parse(event.data);

                if (message.Server_Start_Time) {
                    this.noteServer(message.Server_Start_Time);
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

        socket.onclose = () => this.lose(socket);

        socket.onerror = (err) => {
            if (this.ws !== socket) return;
            console.error("WebSocket error", err);
        };
    }

    // The server sends its start time first on each connection, and again on every open connection when it is reset
    // without restarting. A reset leaves the connection and command IDs as they were, so a connection is counted as
    // opened to whichever instance has most recently sent a start time on it.
    private noteServer(startTime: string) {
        const connection = this.openConnection;
        if (connection === null) return;
        if (startTime === this.latestStartTime) {
            this.latestServerTo = connection;
        } else {
            this.latestStartTime = startTime;
            this.latestServerFrom = this.latestServerTo = connection;
            this.emit('serverChanged');
        }
    }

    private checkTraffic(socket: WebSocket) {
        const now = performance.now();
        // A late check excuses the silence once until something arrives, as checks that are always late, such as while
        // the browser keeps throttling timers, must still give up on a socket that has gone silent.
        if (now - this.lastCheckAt > WATCHDOG_STALL_MS && !this.stallExcused) {
            this.lastTrafficAt = now;
            this.stallExcused = true;
        }
        this.lastCheckAt = now;

        const limit = this.heard
            ? Math.max(SILENCE_MIN_MS, SILENCE_TICKS * this.speedDivisor * SERVER_STATUS_PERIOD_MS)
            : CONNECT_TIMEOUT_MS;
        if (now - this.lastTrafficAt > limit) {
            console.warn(`Nothing received on the WebSocket for ${Math.round(now - this.lastTrafficAt)} ms`);
            this.lose(socket);
        }
    }

    // Report that the socket is lost and schedule a new one. The socket is closed here instead of waiting for it to
    // report its closing, as closing a connection to a vanished host waits for a reply that never comes.
    private lose(socket: WebSocket) {
        if (this.ws !== socket) return;
        this.ws = null;
        this.openConnection = null;
        window.clearInterval(this.watchdogTimer);
        socket.close();
        console.log("WebSocket disconnected");
        this.emit('disconnected');
        if (this.shouldReconnect) {
            this.reconnectTimer = window.setTimeout(() => this.connect(), RECONNECT_DELAY_MS);
        }
    }

    sendThrottle(intervalTicks: number) {
        if (this.ws && this.ws.readyState === WebSocket.OPEN) {
            this.ws.send(intervalTicks.toString());
            // The server takes anything below 1 as 1. Silence is counted afresh, as a shorter interval only starts once
            // the server has read it.
            this.speedDivisor = Math.max(1, intervalTicks);
            this.lastTrafficAt = performance.now();
        }
    }

    disconnect() {
        this.shouldReconnect = false;
        window.clearTimeout(this.reconnectTimer);
        if (this.ws) this.lose(this.ws);
    }
}

export const wsClient = new PruntWebSocket();

function isCommandEnd(update: GcodeCommandUpdate): boolean {
    return Boolean(update)
        && typeof update.ID === 'string'
        && (update.Kind === 'Completed' || update.Kind === 'Cancelled' || update.Kind === 'Failed');
}

// The final update of recently ended commands that nothing was waiting for yet, all from the latest server instance. A
// command can end before the reply that carries its ID arrives, and the connection that its end came on can close in
// between, so these are kept when the connection changes. A server that restarts numbers its commands afresh, so they
// are dropped when another instance is heard from.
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
    waiters.forEach(waiter => waiter(null));
});

wsClient.on('serverChanged', () => endedCommands.clear());

/** Wait for the final update, Completed, Cancelled or Failed, of the command with this ID. Connection is
 *  currentConnection() from just before the command was submitted. An update that has already arrived is returned if
 *  that connection was opened to the latest server instance, as another instance may have used the same ID. Otherwise
 *  this resolves to null if no connection was open then or another one is open now, as the update may have been sent
 *  while none was open, and if the connection drops first, as the update may then never arrive. The reply that carried
 *  the ID is taken as coming from the instance the connection was opened to, which is only wrong if the server
 *  restarted and the new instance answered before the page heard from it. */
export function waitForCommandEnd(id: string, connection: number | null): Promise<GcodeCommandUpdate | null> {
    const ended = endedCommands.get(id);
    if (ended && wsClient.openedToLatestServer(connection)) {
        endedCommands.delete(id);
        return Promise.resolve(ended);
    }
    if (connection === null || wsClient.currentConnection() !== connection) return Promise.resolve(null);
    return new Promise(resolve => {
        commandWaiters.get(id)?.(null);
        commandWaiters.set(id, resolve);
    });
}
