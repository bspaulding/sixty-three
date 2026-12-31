// Acceptance test: four bots play a full game through the browser UI.
// Exits 0 only if the game finishes and every invariant holds.
const playwright = require("playwright");
const {
  HAND_SIZE,
  randomSuit,
  chooseShedding,
  chooseCardToPlay,
} = require("./strategy");

// Override when the app is served elsewhere, e.g. by the backend itself.
const APP_URL = process.env.APP_URL ?? "http://localhost:3001";
const HEADLESS = true;
const PLAYER_NAMES = ["one", "two", "three", "four"];
const WINNING_SCORE = 200;
// Every round scores points, so a healthy game ends well within this.
const MAX_MOVES = 1500;
// How long the server or a page may take before we call it stuck.
const TIMEOUT_MS = 10000;
const POLL_MS = 50;

class TestFailure extends Error {}

const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms));

// Resolves true once the predicate holds, or false after TIMEOUT_MS.
async function eventually(predicate, deadline = Date.now() + TIMEOUT_MS) {
  if (await predicate()) return true;
  if (Date.now() > deadline) return false;
  await sleep(POLL_MS);
  return eventually(predicate, deadline);
}

// ---- Reading pages ----

// Reads everything we care about in one go, so it is internally consistent.
const snapshot = (page) =>
  page.evaluate(() => {
    const textsOf = (selector) =>
      [...document.querySelectorAll(selector)].map((el) => el.textContent);
    return {
      text: document.body.innerText,
      errors: textsOf(".error"),
      hand: [...document.querySelectorAll(".player-hand-view .card")].map(
        (el) => el.id
      ),
      trump: textsOf("#trump-suit").join("").toLowerCase(),
      scores: textsOf(".scores tbody td").map(Number),
    };
  });

// The first marker found on the page tells us what the player is looking at.
const PHASE_MARKERS = [
  ["gameOver", "Game is Over!"],
  ["waitBid", "Waiting for a bid from"],
  ["bid", "Enter Bid:"],
  ["waitTrump", "waiting on trump to be selected"],
  ["pickTrump", "Please select a trump suit"],
  ["discard", "click on cards to select them"],
  ["waitDiscard", "you have discarded"],
  ["play", "click a card to play it"],
  ["waitPlay", "to play a card"],
];

const phaseOf = ({ text }) =>
  PHASE_MARKERS.find(([, marker]) => text.includes(marker))?.[0] ?? "unknown";

// ---- Failures ----

// Playwright errors end in a call log that says which control it was waiting
// for and why. Keep that, without the color codes, repeats and stack trace.
const reasonOf = (error) =>
  [
    ...new Set(
      error.message
        .replace(/\u001b\[\d+m/g, "")
        .split("\n")
        .map((line) => line.trim())
        .filter(Boolean)
    ),
  ]
    .slice(0, 8)
    .join("\n");

const describePage = (player, view) =>
  [
    `--- page of player "${player.name}" ---`,
    view.text.trim() || "(empty page)",
    `cards in hand: ${view.hand.join(", ") || "(none)"}`,
  ].join("\n");

// A page that is broken or gone must not hide the failure being reported.
const readPage = (player) =>
  snapshot(player.page).then(
    (view) => describePage(player, view),
    () => `--- page of player "${player.name}" could not be read ---`
  );

async function failure(players, expected, actual) {
  const pages = await Promise.all(players.map(readPage));
  const names = players.map((p) => `"${p.name}"`).join(", ");
  return new TestFailure(
    [
      `Player ${names}: expected ${expected}, but ${actual}.`,
      ...pages,
    ].join("\n")
  );
}

async function assertNoErrors(players) {
  const views = await Promise.all(players.map((p) => snapshot(p.page)));
  const bad = views.findIndex((view) => view.errors.length > 0);
  if (bad >= 0) {
    throw await failure(
      [players[bad]],
      "no error on the page",
      `it shows: ${views[bad].errors.join("; ")}`
    );
  }
}

// ---- Server synchronization ----

// Records the game messages a page receives, so that we can wait for the
// server to answer a move instead of guessing with sleeps.
function recordMessages(page) {
  const messages = [];
  page.on("websocket", (socket) =>
    socket.on("framereceived", ({ payload }) => {
      try {
        const message = JSON.parse(payload);
        if (["State", "ErrorResponse"].includes(message.type)) {
          messages.push(message);
        }
      } catch {
        // Not one of ours (e.g. the dev server's hot reload socket).
      }
    })
  );
  return messages;
}

const nextFrame = (page) =>
  page.evaluate(
    () =>
      new Promise((resolve) =>
        requestAnimationFrame(() => requestAnimationFrame(resolve))
      )
  );

// Performs a server-bound action, then waits until the server has answered it
// and every player has been sent the new state.
async function sendAndSync(player, players, description, action) {
  const seen = players.map((p) => p.messages.length);
  const newMessages = (p) => p.messages.slice(seen[players.indexOf(p)]);
  const received = (p) => newMessages(p).some((m) => m.type === "State");
  const rejection = () =>
    newMessages(player).find((m) => m.type === "ErrorResponse");

  try {
    await action();
  } catch (error) {
    throw await failure(
      [player],
      `the controls to work so that it ${description}`,
      `using them failed: ${reasonOf(error)}`
    );
  }

  if (!(await eventually(() => received(player) || rejection()))) {
    throw await failure(
      [player],
      `the server to answer after it ${description}`,
      `nothing arrived within ${TIMEOUT_MS}ms`
    );
  }
  if (rejection()) {
    throw await failure(
      [player],
      `the server to accept that it ${description}`,
      `it answered with an error: ${rejection().payload}`
    );
  }
  if (!(await eventually(() => players.every(received)))) {
    const missed = players.filter((p) => !received(p));
    throw await failure(
      missed,
      `the new state after player "${player.name}" ${description}`,
      `none arrived within ${TIMEOUT_MS}ms`
    );
  }
  await Promise.all(players.map((p) => nextFrame(p.page)));
}

// ---- Moves ----

const clickCards = (page, cardIds) =>
  cardIds.reduce(
    (previous, cardId) => previous.then(() => page.click(`#${cardId}`)),
    Promise.resolve()
  );

const move = (description, action) => ({ description, action });

function bidMove({ page }, view) {
  return view.text.includes("The bid belongs to")
    ? move("passed on the bid", () => page.click("#pass-bid"))
    : move("bid 25", async () => {
        await page.fill("#enter-bid", "25");
        // Let the app re-render with the new bid before submitting it.
        await nextFrame(page);
        await page.click("#submit-bid");
      });
}

function pickTrumpMove({ page }) {
  const suit = randomSuit();
  return move(`picked ${suit} as trump`, () =>
    page.click(`#select-trump-${suit}`)
  );
}

async function discardMove({ page, partner }, view) {
  const partnerHand = (await snapshot(partner().page)).hand;
  const { kind, cards } = chooseShedding(view.trump, view.hand, partnerHand);
  return move(`chose to ${kind} ${cards.join(", ")}`, async () => {
    await clickCards(page, cards);
    await page.click(`#${kind}-cards`);
  });
}

async function playMove(player, view) {
  if (view.hand.length === 0) {
    throw await failure(
      [player],
      "cards in hand on its turn to play",
      "it has none"
    );
  }
  const cardId = chooseCardToPlay(view.trump, view.hand);
  return move(`played ${cardId}`, () => player.page.click(`#${cardId}`));
}

const MOVES = {
  bid: bidMove,
  pickTrump: pickTrumpMove,
  discard: discardMove,
  play: playMove,
};

// Once nobody has cards left to shed, everyone must hold exactly six.
async function assertHandsAfterDiscarding(players) {
  const views = await Promise.all(players.map((p) => snapshot(p.page)));
  if (views.some((view) => phaseOf(view) === "discard")) return;
  const bad = views.findIndex((view) => view.hand.length !== HAND_SIZE);
  if (bad >= 0) {
    throw await failure(
      [players[bad]],
      `${HAND_SIZE} cards once discarding and passing are done`,
      `it holds ${views[bad].hand.length}`
    );
  }
}

// Returns { kind: "waiting" | "moved" | "gameOver" }; failures are thrown.
async function nextMove(player, players) {
  await player.page.bringToFront();
  const view = await snapshot(player.page);
  const phase = phaseOf(view);

  if (phase === "gameOver") return { kind: "gameOver", scores: view.scores };
  if (phase.startsWith("wait")) return { kind: "waiting" };
  if (!MOVES[phase]) {
    throw await failure([player], "a game screen", "it shows something else");
  }

  const { description, action } = await MOVES[phase](player, view);
  await sendAndSync(player, players, description, action);
  console.log(`${player.name} ${description}`);
  await assertNoErrors(players);

  // Every accepted move changes what its player sees.
  const changed = await eventually(
    async () =>
      JSON.stringify(await snapshot(player.page)) !== JSON.stringify(view)
  );
  if (!changed) {
    throw await failure(
      [player],
      `its page to change after it ${description}`,
      "it stayed the same"
    );
  }
  if (phase === "discard") await assertHandsAfterDiscarding(players);

  return { kind: "moved" };
}

// ---- Game ----

// Gives each player a turn, in order. Stops at the first failure.
const takeTurns = (players) =>
  players.reduce(
    async (previous, player) => [
      ...(await previous),
      await nextMove(player, players),
    ],
    Promise.resolve([])
  );

async function assertFinalScores(players, outcomes) {
  const scores = outcomes.map((outcome) => outcome.scores.join(" to "));
  if (new Set(scores).size !== 1) {
    throw await failure(
      players,
      "all four players to see the same score",
      `they see ${scores.join(" / ")}`
    );
  }
  if (!outcomes[0].scores.some((score) => score >= WINNING_SCORE)) {
    throw await failure(
      players,
      `a team to have at least ${WINNING_SCORE} when the game is over`,
      `the score is ${scores[0]}`
    );
  }
  return scores[0];
}

// Plays until all four players see the game is over.
async function playGame(players, moves = 0, lastMoveAt = Date.now()) {
  const outcomes = await takeTurns(players);
  await assertNoErrors(players);

  if (outcomes.every((outcome) => outcome.kind === "gameOver")) {
    return assertFinalScores(players, outcomes);
  }

  const moved = outcomes.filter((outcome) => outcome.kind === "moved").length;
  if (moves + moved > MAX_MOVES) {
    throw await failure(
      players,
      `the game to end within ${MAX_MOVES} moves`,
      "it is still going"
    );
  }
  if (moved === 0) {
    if (Date.now() - lastMoveAt > TIMEOUT_MS) {
      throw await failure(
        players,
        `someone to have a move, or all four to see "Game is Over!"`,
        `nobody could move for ${TIMEOUT_MS}ms`
      );
    }
    await sleep(POLL_MS);
  }
  return playGame(players, moves + moved, moved ? Date.now() : lastMoveAt);
}

// ---- Setup ----

async function signIn(page, name, roomId) {
  await page.goto(APP_URL);
  await page.fill("#player-name", name);
  await page.click("#submit-player-name");

  if (roomId) {
    await page.fill('input[name="room-id"]', roomId);
    await page.click("#join-room");
  } else {
    await page.click("#create-room");
  }
  return page.locator("#room-id").innerText();
}

async function joinPlayer(context, name, roomId) {
  const page = await context.newPage();
  page.setDefaultTimeout(TIMEOUT_MS);
  const player = { name, page, messages: recordMessages(page) };
  try {
    return { player, roomId: await signIn(page, name, roomId) };
  } catch (error) {
    const expected = `to ${roomId ? "join" : "create"} a room at ${APP_URL}`;
    throw await failure([player], expected, `it failed: ${reasonOf(error)}`);
  }
}

// Seats are assigned in join order, so partners joined two apart.
const seat = (players) =>
  players.map((player, i) => ({
    ...player,
    partner: () => players[(i + 2) % players.length],
  }));

async function joinPlayers(context) {
  const [hostName, ...guestNames] = PLAYER_NAMES;
  const host = await joinPlayer(context, hostName);
  const guests = await guestNames.reduce(
    async (previous, name) => [
      ...(await previous),
      (await joinPlayer(context, name, host.roomId)).player,
    ],
    Promise.resolve([])
  );
  return seat([host.player, ...guests]);
}

async function runTest(browser) {
  const players = await joinPlayers(await browser.newContext());
  const [host] = players;
  await sendAndSync(host, players, "started the game", () =>
    host.page.click("#start-game")
  );
  await assertNoErrors(players);
  return playGame(players);
}

async function main() {
  const browser = await playwright.chromium.launch({ headless: HEADLESS });
  try {
    const score = await runTest(browser);
    console.log(`PASS: game is over, final score ${score}.`);
  } finally {
    await browser.close();
  }
}

main().catch((error) => {
  const reason = error instanceof TestFailure ? error.message : error.stack;
  console.error(`FAIL: ${reason}`);
  process.exitCode = 1;
});
