import "./main.css";
import { Elm } from "./Main.elm";

// Shared by every tab of this browser, so the newest tab resumes the same seat.
const TOKEN_KEY = "sixty-three.token";
const RECONNECT_DELAY_MS = 1000;

function getSocketHost() {
  const { host, port, protocol } = window.location;
  if (port === "3001") {
    return `ws://${host.split(":")[0]}:3000`;
  } else {
    // host includes port, hostname does not, so no need to append port here
    return `${protocol === "https:" ? "wss" : "ws"}://${host}`;
  }
}

// Storage can be unavailable (private browsing); play then goes on without
// being able to rejoin after a reload.
const readToken = () => {
  try {
    return window.localStorage.getItem(TOKEN_KEY);
  } catch {
    return null;
  }
};

const writeToken = (token) => {
  try {
    window.localStorage.setItem(TOKEN_KEY, token);
  } catch {
    // See readToken.
  }
};

// Not secret. crypto.randomUUID is only available over https.
const randomId = () =>
  Array.from(crypto.getRandomValues(new Uint32Array(4)), (n) =>
    n.toString(16)
  ).join("-");

const app = Elm.Main.init({
  node: document.getElementById("root"),
  flags: { token: readToken(), tabId: randomId() },
});

// Keeps a socket open until the app asks to disconnect. `current` is the one
// thing that changes: which socket that is.
const connection = { current: null, stopped: false };

function connect() {
  const socket = new WebSocket(getSocketHost());
  connection.current = socket;

  socket.addEventListener("message", (event) => {
    app.ports.receiveMessage.send(event.data);
  });

  socket.addEventListener("close", () => {
    if (connection.stopped) return;
    app.ports.socketClosed.send(null);
    setTimeout(connect, RECONNECT_DELAY_MS);
  });
}

app.ports.sendMessage.subscribe((message) => {
  if (connection.current.readyState === WebSocket.OPEN) {
    connection.current.send(message);
  }
});

app.ports.storeToken.subscribe(writeToken);

app.ports.disconnect.subscribe(() => {
  connection.stopped = true;
  connection.current.close();
});

connect();
