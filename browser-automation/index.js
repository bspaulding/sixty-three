// Acceptance test, through the browser UI: one bot plays a whole game against
// three CPUs, then two as partners against two. Bots give up their seats for
// good and CPUs take them over. Last, four play a full game, dropping out and
// rejoining along the way, and agree to play again.
// Exits 0 only if the game finishes, a new one starts and every invariant holds.
const playwright = require("playwright");
const {
  HAND_SIZE,
  DEALT_SIZE,
  randomSuit,
  chooseShedding,
  chooseCardToPlay,
} = require("./strategy");
const { stateOf, identityAfter, leaksIn } = require("./privacy");
const {
  tapCard,
  nextFrame,
  scrollsSideways,
  isInReach,
  unreachableCards,
} = require("./hand");
const {
  ACTIONS,
  readLayout,
  problemsIn,
  readCardValues,
} = require("./layout");

// Override when the app is served elsewhere, e.g. by the backend itself.
const APP_URL = process.env.APP_URL ?? "http://localhost:3001";
const HEADLESS = true;
const PLAYER_NAMES = ["one", "two", "three", "four"];
// Seats are taken in join order, then two and three swap, so that the partners
// of the game are not simply those who joined two apart.
const SEATING = ["one", "three", "two", "four"];
const SEAT_PLAYERS = ["PlayerOne", "PlayerTwo", "PlayerThree", "PlayerFour"];
// Most play on phones, held upright; one plays on a desktop.
const LARGE_PHONE = { width: 390, height: 844 };
const SMALL_PHONE = { width: 360, height: 640 };
const DESKTOP = { width: 1280, height: 720 };
const SCREENS = { two: SMALL_PHONE, four: DESKTOP };
const screenFor = (name) => SCREENS[name] ?? LARGE_PHONE;
// The most a hand can hold: what was dealt and the whole kitty.
const LARGEST_HAND = 17;
const WINNING_SCORE = 200;
// Every round scores points, so a healthy game ends well within this.
const MAX_MOVES = 1500;
// How long the server or a page may take before we call it stuck.
const TIMEOUT_MS = 10000;
const POLL_MS = 50;
// Longer than the app waits before reconnecting.
const SETTLE_MS = 2500;
const TOKEN_KEY = "sixty-three.token";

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
      winner: textsOf(".winning-team").join(""),
      scores: textsOf(".scores tbody td").map(Number),
      table: [...document.querySelectorAll(".cards-in-play .card img")].map(
        (el) => el.getAttribute("src")
      ),
      taker: textsOf(".winning-player").join(""),
      roundScores: textsOf(".round-scores tbody td").map(Number),
      stillToConfirm: textsOf(".still-to-confirm").join(""),
    };
  });

// The first marker found on the page tells us what the player is looking at.
const PHASE_MARKERS = [
  ["gameOver", "Game is Over!"],
  ["confirm", "Continue to the next hand"],
  ["waitConfirm", "Waiting for the others to continue"],
  ["waitBid", "Waiting for a bid from"],
  ["bid", "Enter Bid:"],
  ["waitTrump", "waiting on trump to be selected"],
  ["pickTrump", "Please select a trump suit"],
  ["discard", "select cards to discard or pass"],
  ["waitDiscard", "you have discarded"],
  ["play", "tap a card, then confirm to play it"],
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

// Everything any tab has been told that it should not have been, and how many
// states were looked at, so that we know the check was not vacuous.
const privacy = { leaks: [], checked: { State: 0, Resumed: 0 } };

// How often the layout checks ran on a phone, so that they were not vacuous.
const onPhones = {
  largestHands: 0,
  confirmations: 0,
  tables: 0,
  cardValues: 0,
  disconnections: 0,
  actions: new Set(),
};
const isPhone = (page) => page.viewportSize().width < DESKTOP.width;

// No message may have held another player's cards, and no card may be in two
// hands at once.
async function assertNoLeaks(players) {
  if (privacy.leaks.length > 0) {
    throw await failure(
      players,
      "no bot to be told of another's cards",
      `these messages did: ${privacy.leaks.slice(0, 5).join("; ")}`
    );
  }
  const views = await Promise.all(players.map((p) => snapshot(p.page)));
  const held = views.flatMap((view) => view.hand);
  if (new Set(held).size !== held.length) {
    throw await failure(
      players,
      "each card to be in one hand",
      "some card is in two"
    );
  }
}

// On a phone nothing scrolls sideways, everything can be tapped, what moves the
// game on is on screen, and the hand does not cover the table.
async function assertFitsPhone(player) {
  if (!isPhone(player.page)) return;
  const layout = await readLayout(player.page);
  const problems = problemsIn(layout);
  if (problems.length > 0) {
    throw await failure(
      [player],
      "a screen which works on a phone",
      problems.join("; ")
    );
  }
  layout.actions.forEach((id) => onPhones.actions.add(id));
  if (layout.table) onPhones.tables += 1;
}

const assertFitPhones = (players) =>
  players.reduce(async (previous, player) => {
    await previous;
    await assertFitsPhone(player);
  }, Promise.resolve());

// The card values are legible, fit the screen, and can be closed.
async function assertCardValuesReadable(player) {
  const { page } = player;
  if (!isPhone(page) || onPhones.cardValues > 0) return;
  await page.click(".show-card-values");
  await page.waitForSelector(".card-ranks-view");
  const { contrast, onScreen } = await readCardValues(page);
  if (contrast < 128 || !onScreen) {
    throw await failure(
      [player],
      "the card values to be legible and on screen",
      `their contrast is ${contrast} and they are on screen: ${onScreen}`
    );
  }
  await assertFitsPhone(player);
  await page.click(".modal-close");
  onPhones.cardValues += 1;
}

async function assertNoSideScroll(players) {
  const scrolling = await Promise.all(
    players.map((p) => scrollsSideways(p.page))
  );
  const bad = scrolling.indexOf(true);
  if (bad >= 0) {
    throw await failure(
      [players[bad]],
      "no sideways scrolling",
      "the page is wider than the screen"
    );
  }
}

async function assertNoErrors(players) {
  await assertNoLeaks(players);
  await assertNoSideScroll(players);
  await assertFitPhones(players);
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

const parseFrame = (payload) => {
  try {
    return JSON.parse(payload);
  } catch {
    return null; // Not one of ours (e.g. the dev server's hot reload socket).
  }
};

const checkPrivacy = (connId, message) => {
  if (stateOf(message)) privacy.checked[message.type] += 1;
  privacy.leaks.push(
    ...leaksIn(connId, message).map((leak) => `${message.type} sent ${leak}`)
  );
};

// Records the messages a page receives, so that we can wait for the server to
// answer a move instead of guessing with sleeps, and see that a page that left
// a room hears no more of it. Every message is
// also checked for cards its receiver may not see.
function recordMessages(page, sent) {
  const messages = [];
  page.on("websocket", (socket) => {
    let connId = null;
    socket.on("framesent", ({ payload }) => sent.push(payload));
    socket.on("framereceived", ({ payload }) => {
      const message = parseFrame(payload);
      if (!message) return;
      connId = identityAfter(connId, message);
      checkPrivacy(connId, message);
      messages.push(message);
    });
  });
  return messages;
}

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

const tapCards = (page, cardIds) =>
  cardIds.reduce(
    (previous, cardId) => previous.then(() => tapCard(page, cardId)),
    Promise.resolve()
  );

// `isTaken` tells from the mover's page that the server has acted on the move,
// which matters where CPUs move in between.
const move = (description, action, isTaken) => ({
  description,
  action,
  isTaken,
});

const hasLeft = (phase) => (view) => phaseOf(view) !== phase;

const noLongerHolds = (cardIds) => (view) =>
  cardIds.every((cardId) => !view.hand.includes(cardId));

function bidMove({ page }, view) {
  // The CPUs may bid, and hand the turn back, before we look again.
  const isTaken = (after) =>
    phaseOf(after) !== "bid" || after.text !== view.text;
  return view.text.includes("The bid belongs to")
    ? move("passed on the bid", () => page.click("#pass-bid"), isTaken)
    : move(
        "bid 25",
        async () => {
          await page.fill("#enter-bid", "25");
          // Let the app re-render with the new bid before submitting it.
          await nextFrame(page);
          await page.click("#submit-bid");
        },
        isTaken
      );
}

function pickTrumpMove({ page }) {
  const suit = randomSuit();
  return move(
    `picked ${suit} as trump`,
    () => page.click(`#select-trump-${suit}`),
    hasLeft("pickTrump")
  );
}

// Partners sit opposite each other. A CPU partner has no page to look at.
const partnerOf = (player, players, seating) => {
  const partner = seating[(seating.indexOf(player.name) + 2) % seating.length];
  return players.find(({ name }) => name === partner);
};

async function discardMove(player, view, partner) {
  const { page } = player;
  if (view.hand.length === LARGEST_HAND) await assertWholeHandInReach(player);
  const partnerHand = partner ? (await snapshot(partner.page)).hand : [];
  const { kind, cards } = chooseShedding(view.trump, view.hand, partnerHand);
  return move(
    `chose to ${kind} ${cards.join(", ")}`,
    async () => {
      await tapCards(page, cards);
      await page.click(`#${kind}-cards`);
    },
    noLongerHolds(cards)
  );
}

async function assertWholeHandInReach(player) {
  const { hand } = await snapshot(player.page);
  const missed = await unreachableCards(player.page, hand);
  if (missed.length > 0) {
    throw await failure(
      [player],
      `all ${hand.length} cards to be in reach, a page at a time`,
      `these were not: ${missed.join(", ")}`
    );
  }
  if (isPhone(player.page)) onPhones.largestHands += 1;
}

const popped = (page) =>
  page.locator(".card.popped").evaluateAll((cards) => cards.map((c) => c.id));

// Tapping pops a card, another tap moves the pop, and tapping elsewhere puts it
// back. None of it may tell the server anything.
async function popToConfirm(player, cardId, hand) {
  const { page, sent } = player;
  const before = sent.length;
  const expect = async (cards, after) => {
    const actual = await popped(page);
    const offers = await page.locator("#confirm-play").count();
    if (actual.join() !== cards.join() || offers !== cards.length) {
      throw await failure(
        [player],
        `"${cards.join()}" to be popped after ${after}`,
        `"${actual.join()}" is, with ${offers} confirmation buttons`
      );
    }
  };
  const other = hand.find((id) => id !== cardId);
  if (other) {
    await tapCard(page, other);
    await expect([other], `tapping ${other}`);
  }
  await tapCard(page, cardId);
  await expect([cardId], `tapping ${cardId}`);
  await page.click("#room-id");
  await nextFrame(page);
  await expect([], "tapping elsewhere");
  await tapCard(page, cardId);
  await expect([cardId], `tapping ${cardId} again`);

  await page.evaluate(() => window.scrollTo(0, 0));
  const inReach = await Promise.all(
    ["#confirm-play", `#${cardId}`].map((s) => isInReach(page, s))
  );
  if (!inReach.every(Boolean)) {
    throw await failure(
      [player],
      "the popped card and its button on screen without scrolling",
      `they are not: button ${inReach[0]}, card ${inReach[1]}`
    );
  }
  if (sent.length !== before) {
    throw await failure(
      [player],
      "tapping cards to send nothing",
      `it sent ${sent.slice(before).join("; ")}`
    );
  }
  await assertFitsPhone(player);
  if (isPhone(page)) onPhones.confirmations += 1;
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
  return move(
    `played ${cardId}`,
    async () => {
      await assertFitsPhone(player);
      await assertCardValuesReadable(player);
      await popToConfirm(player, cardId, view.hand);
      await player.page.click("#confirm-play");
    },
    noLongerHolds([cardId])
  );
}

const MOVES = {
  bid: bidMove,
  pickTrump: pickTrumpMove,
  discard: discardMove,
  play: playMove,
  confirm: confirmMove,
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

// ---- Between rounds ----

const snapshots = (players) =>
  Promise.all(players.map((p) => snapshot(p.page)));

const isRoundOnShow = (view) => view.roundScores.length > 0;

// The table is turned to face its viewer, but holds the same cards for all.
const lastTrickOf = (view) =>
  JSON.stringify([[...view.table].sort(), view.taker, view.roundScores]);

// All four must be shown the same last trick, who took it and what the round
// was worth, and nothing may have been dealt.
async function assertRoundOnShow(players) {
  const views = await snapshots(players);
  const bad = views.findIndex(
    (view) =>
      view.table.length !== PLAYER_NAMES.length ||
      !view.taker.includes("takes the trick") ||
      !isRoundOnShow(view) ||
      view.hand.length > 0 ||
      lastTrickOf(view) !== lastTrickOf(views[0])
  );
  if (bad >= 0) {
    throw await failure(
      [players[bad]],
      "the last trick and the round's score, and no new hand",
      "it shows something else"
    );
  }
}

// Every player who has not confirmed is named to all four, and no one else.
async function assertAwaiting(players, names) {
  const views = await snapshots(players);
  const expected = `Still to confirm: ${names.join(", ")}`;
  const sorted = (line) => line.split(/: |, /).sort().join();
  const bad = views.findIndex(
    (view) => sorted(view.stillToConfirm) !== sorted(expected)
  );
  if (bad >= 0) {
    throw await failure(
      [players[bad]],
      `it to say "${expected}"`,
      `it says "${views[bad].stillToConfirm}"`
    );
  }
}

async function assertNextHandDealt(players) {
  const views = await snapshots(players);
  const bad = views.findIndex(
    (view) => isRoundOnShow(view) || view.hand.length !== DEALT_SIZE
  );
  if (bad >= 0) {
    throw await failure(
      [players[bad]],
      `a new hand of ${DEALT_SIZE} once all four have confirmed`,
      `it holds ${views[bad].hand.length}`
    );
  }
}

const unconfirmedNames = async (players) => {
  const views = await snapshots(players);
  return players
    .filter((_player, seat) => phaseOf(views[seat]) === "confirm")
    .map((p) => p.name);
};

function confirmMove({ page }) {
  return move(
    "confirmed the end of the round",
    () => page.click("#confirm-round"),
    hasLeft("confirm")
  );
}

// The checks that follow a move, given who was still to confirm before it.
async function assertRoundBoundary(players, phase, pending) {
  if (phase === "play") {
    const views = await snapshots(players);
    if (!views.some(isRoundOnShow)) return;
    await assertRoundOnShow(players);
    // After the winning trick it is `playAgain` that checks who is awaited.
    if (views.every((view) => view.winner === "")) {
      await assertAwaiting(players, PLAYER_NAMES);
    }
  }
  if (phase !== "confirm") return;
  if (pending.length === 1) return assertNextHandDealt(players);
  await assertRoundOnShow(players);
  await assertAwaiting(players, await unconfirmedNames(players));
}

// ---- Playing again ----

// The finished game stays on show to all four: its result, its scores and the
// last trick.
async function assertResultOnShow(players, { scores, winner }) {
  await assertRoundOnShow(players);
  const views = await snapshots(players);
  const bad = views.findIndex(
    (view) => view.winner !== winner || view.scores.join() !== scores.join()
  );
  if (bad >= 0) {
    throw await failure(
      [players[bad]],
      `the result "${winner}" to stay until all four agree to play again`,
      "it shows something else"
    );
  }
}

// Each is rejoined during the game over screen, just before their turn to agree:
// one who has already agreed, then one who has not.
const GAME_OVER_REJOINS = [
  [],
  [
    { leave: reload, seat: 0 },
    { leave: closeAndReopen, seat: 1 },
  ],
  [{ leave: dropSocket, seat: 0 }],
  [{ leave: openSecondTab, seat: 3 }],
];

const agreeToPlayAgain = (player, players) =>
  sendAndSync(player, players, "agreed to play again", () =>
    player.page.click("#play-again")
  );

async function assertNewGame(players) {
  await assertNextHandDealt(players);
  const views = await snapshots(players);
  const bad = views.findIndex(
    (view) =>
      view.winner !== "" ||
      view.scores.join() !== "0,0" ||
      !["bid", "waitBid"].includes(phaseOf(view))
  );
  if (bad >= 0) {
    throw await failure(
      [players[bad]],
      "a new game with no score, open to bidding",
      "it shows something else"
    );
  }
}

// All four agree in turn. Nothing may be reset before the last of them does.
async function playAgain(players, result, seat = 0) {
  const rejoined = await GAME_OVER_REJOINS[seat].reduce(
    async (previous, check) => rejoin(await previous, check),
    players
  );
  await assertResultOnShow(rejoined, result);
  await assertAwaiting(rejoined, PLAYER_NAMES.slice(seat));
  await agreeToPlayAgain(rejoined[seat], rejoined);
  console.log(`${rejoined[seat].name} agreed to play again`);
  await assertNoErrors(rejoined);
  if (seat + 1 < rejoined.length) {
    return playAgain(rejoined, result, seat + 1);
  }
  await assertNewGame(rejoined);
  return rejoined;
}

// Someone who joins after the start has no seat, so is offered nothing to do.
async function assertLateJoinerHasNoSeat(browser, roomId) {
  const { player } = await joinPlayer(browser, "five", roomId);
  if (!(await shows(player.page, "there is no seat for you"))) {
    throw await failure([player], "to be told there is no seat", "it was not");
  }
  const { hand } = await snapshot(player.page);
  const offered = await player.page.locator("#start-game").count();
  if (hand.length > 0 || offered > 0) {
    throw await failure([player], "no cards and no way to start", "it has one");
  }
  await assertNoErrors([player]);
  console.log("a late joiner was offered no seat");
  await leaveRoom(player);
  console.log("the late joiner left");
  await player.context.close();
}

// ---- Seats ----

// Who the page shows in each seat, in order.
const seatsOf = (page) => page.locator(".seat-occupant").allInnerTexts();

// Every player sees these names in the seats, with their own one marked.
async function assertSeated(players, names) {
  await players.reduce(async (previous, player) => {
    await previous;
    const expected = names
      .map((name) => (name === player.name ? `${name} (you)` : name))
      .join(", ");
    const shown = async () => (await seatsOf(player.page)).join(", ");
    if (!(await eventually(async () => (await shown()) === expected))) {
      throw await failure(
        [player],
        `the seats to hold ${expected}`,
        `they hold ${await shown()}`
      );
    }
  }, Promise.resolve());
}

// Anyone in the room can swap two seats, here the last to join.
async function swapSeats(players) {
  const { page } = players[players.length - 1];
  await assertSeated(players, PLAYER_NAMES);
  await page.click("#seat-2");
  await assertFitPhones(players);
  await page.click("#seat-3");
  await assertSeated(players, SEATING);
  await assertNoErrors(players);
  console.log("seats two and three were swapped");
  return players;
}

// The game puts each player where the lobby showed them.
async function assertPlayingFromSeats(players) {
  const misplaced = players.find(({ messages, name }) => {
    const connId = messages.reduce(identityAfter, null);
    const state = messages.map(stateOf).filter(Boolean).at(-1);
    return (
      state?.playersByConnId[connId] !== SEAT_PLAYERS[SEATING.indexOf(name)]
    );
  });
  if (misplaced) {
    throw await failure(
      [misplaced],
      "to play from the seat it had in the lobby",
      "it does not"
    );
  }
}

// ---- Leaving for good ----

const countOf = (page, selector) => page.locator(selector).count();

// On the screen that offers a room, and in none.
const isOutOfRoom = async ({ page }) =>
  (await countOf(page, "#create-room")) === 1 &&
  (await countOf(page, "#room-id")) === 0 &&
  (await countOf(page, ".card")) === 0;

async function assertOutOfRoom(player, how) {
  if (!(await eventually(() => isOutOfRoom(player)))) {
    throw await failure(
      [player],
      `to be out of the room after it ${how}`,
      "it is not"
    );
  }
}

// Opens the dialog, which must itself work on a phone.
async function askToLeave(player) {
  await player.page.click("#leave-game");
  await player.page.waitForSelector("#confirm-leave");
  await assertFitsPhone(player);
}

// Asking to leave and then staying must change nothing.
async function cancelLeaving(player) {
  const before = await screenOf(player.page);
  await askToLeave(player);
  await player.page.click("#cancel-leave");
  await assertRestored(player, before, "decided not to leave");
}

async function leaveRoom(player) {
  await askToLeave(player);
  await player.page.click("#confirm-leave");
  await assertOutOfRoom(player, "left");
}

async function enterRoom(player, roomId) {
  await player.page.fill('input[name="room-id"]', roomId);
  await assertFitsPhone(player);
  await player.page.click("#join-room");
  await player.page.waitForSelector("#room-id");
}

// The first player starts, and all are dealt a new game.
async function startGame(players) {
  const [host] = players;
  await sendAndSync(host, players, "started the game", () =>
    host.page.click("#start-game")
  );
  await assertNoErrors(players);
  await assertNewGame(players);
}

async function makeOneBid(players) {
  const views = await snapshots(players);
  const seat = views.findIndex((view) => phaseOf(view) === "bid");
  if (seat < 0) {
    throw await failure(players, "someone to have the bid", "nobody does");
  }
  await nextMove(players[seat], players);
}

async function assertLeavingBeforeStart(players, roomId) {
  const [host, , , last] = players;
  const names = players.map(({ name }) => name);
  await assertSeated(players, names);
  await assertFitPhones(players);
  await cancelLeaving(last);
  await leaveRoom(last);
  const gone = await eventually(
    async () => !(await snapshot(host.page)).text.includes(last.name)
  );
  if (!gone) {
    throw await failure([host], `"${last.name}" to be gone`, "it is listed");
  }
  await assertSeated(players.slice(0, 3), [...names.slice(0, 3), "CPU"]);
  await enterRoom(last, roomId);
  await assertSeated(players, names);
  console.log(`${last.name} left before the start, and joined again`);
}

// Returns { kind: "waiting" | "moved" | "gameOver" }; failures are thrown.
async function nextMove(player, players) {
  await player.page.bringToFront();
  const view = await snapshot(player.page);
  const phase = phaseOf(view);

  if (phase === "gameOver") {
    return { kind: "gameOver", scores: view.scores, winner: view.winner };
  }
  if (phase.startsWith("wait")) return { kind: "waiting" };
  if (!MOVES[phase]) {
    throw await failure([player], "a game screen", "it shows something else");
  }

  const partner = partnerOf(player, players, SEATING);
  const { description, action } = await MOVES[phase](player, view, partner);
  const pending = await unconfirmedNames(players);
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
  await assertRoundBoundary(players, phase, pending);

  return { kind: "moved", phase, pending: pending.length };
}

// ---- Games against CPUs ----

// Every message any of them has been sent, which grows as long as the game
// goes on.
const heardBy = (players) =>
  players.reduce((total, { messages }) => total + messages.length, 0);

// Makes the player's move, if they have one, and waits for their page to show
// that it was taken. Resolves to whether there was one.
async function moveAmongCpus(player, players, seating) {
  await player.page.bringToFront();
  const view = await snapshot(player.page);
  const phase = phaseOf(view);
  if (phase === "gameOver" || phase.startsWith("wait")) return false;
  if (!MOVES[phase]) {
    throw await failure([player], "a game screen", "it shows something else");
  }

  const partner = partnerOf(player, players, seating);
  const { description, action, isTaken } = await MOVES[phase](
    player,
    view,
    partner
  );
  const seen = player.messages.length;
  // A CPU's move would clear an error from the page, so read the messages.
  const rejection = () =>
    player.messages.slice(seen).find((m) => m.type === "ErrorResponse");
  try {
    await action();
  } catch (error) {
    throw await failure(
      [player],
      `the controls to work so that it ${description}`,
      `using them failed: ${reasonOf(error)}`
    );
  }
  const answered = await eventually(
    async () => rejection() || isTaken(await snapshot(player.page))
  );
  if (rejection() || !answered) {
    throw await failure(
      [player],
      `the game to go on after it ${description}`,
      rejection() ? `it was refused: ${rejection().payload}` : "it did not"
    );
  }
  console.log(`${player.name} ${description}`);
  await assertNoErrors(players);
  return true;
}

// Plays the people's moves, leaving the rest to the CPUs, until `isDone`.
async function playAmongCpus(
  players,
  seating,
  isDone,
  { moves = 0, heard = 0, heardAt = Date.now() } = {}
) {
  if (await isDone(await snapshots(players))) return;

  const made = await players.reduce(
    async (previous, player) =>
      (await previous) +
      Number(await moveAmongCpus(player, players, seating)),
    Promise.resolve(0)
  );
  if (moves + made > MAX_MOVES) {
    throw await failure(
      players,
      `to be done within ${MAX_MOVES} moves`,
      "it is still going"
    );
  }
  const now = heardBy(players);
  if (now === heard && made === 0) {
    if (Date.now() - heardAt > TIMEOUT_MS) {
      throw await failure(
        players,
        "the CPUs to move, or someone to have a move",
        `nothing happened for ${TIMEOUT_MS}ms`
      );
    }
    await sleep(POLL_MS);
  }
  return playAmongCpus(players, seating, isDone, {
    moves: moves + made,
    heard: now,
    heardAt: now === heard ? heardAt : Date.now(),
  });
}

const isGameOver = (views) => views.every((view) => view.winner !== "");

// A new game has no score. The CPUs may already be bidding in it.
const isNewGame = (views) =>
  views.every(
    (view) =>
      view.winner === "" &&
      view.scores.join() === "0,0" &&
      view.roundScores.length === 0 &&
      view.hand.length >= DEALT_SIZE
  );

// The first round has been scored, and the next one dealt.
const isSecondRound = (views) =>
  views.every(
    (view) =>
      view.scores.join() !== "0,0" &&
      view.roundScores.length === 0 &&
      view.hand.length > 0
  );

// Who the page names as winners when the seats hold these.
const winnersOf = (seated, [odds, evens]) => {
  const [first, third] = seated.filter(
    (_name, seat) => seat % 2 === (odds > evens ? 0 : 1)
  );
  return `${first} and ${third} win!`;
};

// What the game calls whoever is in each seat.
const inGameNames = (seating) =>
  seating.map((name, index) => (name === "CPU" ? `CPU ${index + 1}` : name));

// A whole game to its result, then another once the people ask to play again.
async function playAGame(players, seating) {
  await playAmongCpus(players, seating, isGameOver);
  const views = await snapshots(players);
  const { scores } = views[0];
  const expected = winnersOf(inGameNames(seating), scores);
  const bad = views.findIndex(
    (view) =>
      view.winner !== expected || view.scores.join() !== scores.join()
  );
  if (bad >= 0 || Math.max(...scores) < WINNING_SCORE) {
    throw await failure(
      players,
      `everyone to see "${expected}" at ${scores.join(" to ")}`,
      "they do not"
    );
  }
  await players.reduce(async (previous, player) => {
    await previous;
    await player.page.click("#play-again");
  }, Promise.resolve());
  if (!(await eventually(async () => isNewGame(await snapshots(players))))) {
    throw await failure(
      players,
      "a new game once the people and the CPUs agreed",
      "none was dealt"
    );
  }
  await assertNoErrors(players);
  return `${scores.join(" to ")}, ${expected}`;
}

const pressStart = ({ page }) => page.click("#start-game");

async function assertDealt(players) {
  const dealt = async () =>
    (await snapshots(players)).every((view) => view.hand.length >= DEALT_SIZE);
  if (!(await eventually(dealt))) {
    throw await failure(players, "a hand each", "none was dealt");
  }
}

// One person on a phone, and CPUs in the other seats from the start.
async function assertPlayingAlone(browser) {
  const { player } = await joinPlayer(browser, "solo");
  const seating = ["solo", "CPU", "CPU", "CPU"];
  await assertSeated([player], seating);
  await pressStart(player);
  await assertDealt([player]);
  const result = await playAGame([player], seating);
  console.log(`one played a whole game against three CPUs: ${result}`);
  await player.context.close();
}

// Two people, who swap one of them with a CPU so as to be partners.
async function assertPlayingAsPartners(browser) {
  const { player: host, roomId } = await joinPlayer(browser, "one");
  const { player: guest } = await joinPlayer(browser, "two", roomId);
  const players = [host, guest];
  await assertSeated(players, ["one", "two", "CPU", "CPU"]);
  await guest.page.click("#seat-2");
  await guest.page.click("#seat-3");
  const seating = ["one", "CPU", "two", "CPU"];
  await assertSeated(players, seating);
  await pressStart(guest);
  await assertDealt(players);
  const result = await playAGame(players, seating);
  console.log(`two partners played a whole game against two CPUs: ${result}`);
  await Promise.all(players.map((p) => p.context.close()));
}

// ---- Leaving for good ----

// Each is told who left, and may leave too.
async function assertTold(players, notice) {
  await players.reduce(async (previous, player) => {
    await previous;
    const told = await eventually(
      async () =>
        (await player.page.locator(".departed").allInnerTexts()).join() ===
        notice
    );
    if (!told || (await countOf(player.page, "#leave-game")) !== 1) {
      throw await failure(
        [player],
        `it to say "${notice}" and offer leaving`,
        "it does not"
      );
    }
  }, Promise.resolve());
}

// Two of four leave a game under way. CPUs take their seats, and the other two
// play on. Those who left hear no more of it.
async function assertLeaving(browser) {
  const players = await joinPlayers(browser);
  const [host, leaver, second, fourth] = players;
  const roomId = await host.page.locator("#room-id").innerText();
  await assertLeavingBeforeStart(players, roomId);
  await startGame(players);
  await makeOneBid(players);

  await cancelLeaving(leaver);
  await leaveRoom(leaver);
  const heard = leaver.messages.length;
  await assertTold(
    [host, second, fourth],
    `${leaver.name} left the game. A CPU is playing their seat.`
  );
  await reload(host);
  await leaver.page.reload();
  await assertOutOfRoom(leaver, "left and reloaded");
  console.log(`${leaver.name} left mid game, and a CPU took over`);

  await leaveRoom(second);
  await assertTold(
    [host, fourth],
    `${leaver.name} and ${second.name} left the game. CPUs are playing their seats.`
  );
  await playAmongCpus(
    [host, fourth],
    [host.name, "CPU", "CPU", fourth.name],
    isSecondRound
  );
  await assertNoErrors([host, fourth]);
  console.log("the two left played on against CPUs");
  // Reloading greets the new socket, and that is all it is sent.
  const greetings = ["IdentifyConnection", "SessionToken", "Resumed"];
  const since = leaver.messages
    .slice(heard)
    .filter(({ type }) => !greetings.includes(type));
  if (since.length > 0) {
    throw await failure(
      [leaver],
      "to hear no more of the room it left",
      `it was sent ${JSON.stringify(since)}`
    );
  }

  await enterRoom(leaver, roomId);
  if (!(await shows(leaver.page, "there is no seat for you"))) {
    throw await failure([leaver], "only to watch", "it was given a seat");
  }
  // Someone who comes to watch is told who left before they came.
  await assertTold(
    [leaver],
    `${leaver.name} and ${second.name} left the game. CPUs are playing their seats.`
  );

  await leaveRoom(host);
  await leaveRoom(fourth);
  const everyone = [leaver, second, host, fourth].map(({ name }) => name);
  await assertTold(
    [leaver],
    `${everyone.slice(0, 3).join(", ")}, and ${everyone[3]} left the game. ` +
      "Nobody is playing it now, so it has stopped."
  );
  console.log("a watcher was told who left, and that play had stopped");
  await leaveRoom(leaver);
  await leaver.page.fill('input[name="room-id"]', roomId);
  await leaver.page.click("#join-room");
  if (!(await shows(leaver.page, "No room with id"))) {
    throw await failure([leaver], "the room to be gone", "it is not");
  }
  await assertFitsPhone(leaver);
  console.log("the room was dropped once everyone had left it");

  await Promise.all(players.map((p) => p.context.close()));
}

// ---- Who is connected ----

// Who a page shows a connection status for, and whom of those as disconnected,
// in the lobby and in a game alike.
const presenceOf = (page) =>
  page.evaluate(() => {
    const named = [...document.querySelectorAll(".presence")].map((badge) => {
      const entry = badge.closest(".seat, li");
      const name =
        entry.querySelector(".seat-occupant")?.textContent ??
        entry.firstChild.textContent.trim();
      return { name, gone: badge.textContent === "disconnected" };
    });
    const namesOf = (entries) => entries.map(({ name }) => name).sort();
    return {
      shown: namesOf(named),
      gone: namesOf(named.filter(({ gone }) => gone)),
      waiting: document.querySelectorAll(".presence-waiting").length > 0,
    };
  });

// Each player is shown the status of all the others, and those named in `gone`
// as disconnected.
async function assertPresence(players, { gone, inGame }) {
  await players.reduce(async (previous, player) => {
    await previous;
    const expected = JSON.stringify({
      shown: PLAYER_NAMES.filter((name) => name !== player.name).sort(),
      gone,
      waiting: inGame && gone.length > 0,
    });
    const shown = async () => JSON.stringify(await presenceOf(player.page));
    if (!(await eventually(async () => (await shown()) === expected))) {
      throw await failure(
        [player],
        `it to show connections as ${expected}`,
        `it shows ${await shown()}`
      );
    }
    await assertFitsPhone(player);
    if (gone.length > 0 && isPhone(player.page)) onPhones.disconnections += 1;
  }, Promise.resolve());
}

// Closes the player's page, and resolves to the others.
async function closePage(players, player) {
  await player.page.close();
  return players.filter(({ name }) => name !== player.name);
}

// Opens it again, and resolves to all of them.
async function openAgain(players, player) {
  const reopened = { ...player, ...(await openTab(player.context)) };
  await reopened.page.goto(APP_URL);
  await reopened.page.waitForSelector("#room-id");
  return replacing(players, reopened);
}

async function assertStartRefused(host, missing) {
  const expected = `Cannot start while ${missing} is disconnected.`;
  await host.page.click("#start-game");
  const refused = async () =>
    (await snapshot(host.page)).errors.join() === expected;
  if (!(await eventually(refused))) {
    throw await failure([host], `it to say "${expected}"`, "it does not");
  }
}

// The one whose turn it is goes. The others are told, nothing is played for
// them however long they are gone, and coming back lets the game go on.
async function assertGameWaits(players) {
  const views = await snapshots(players);
  const bidder = players[views.findIndex((view) => phaseOf(view) === "bid")];
  const others = await closePage(players, bidder);
  await assertPresence(others, { gone: [bidder.name], inGame: true });
  const heard = others.map(({ messages }) => messages.length);
  await sleep(SETTLE_MS);
  const moved = others.find(({ messages }, index) =>
    messages.slice(heard[index]).some(({ type }) => type === "State")
  );
  if (moved) {
    throw await failure([moved], "the game to wait", "it went on");
  }
  await assertNoErrors(others);
  const back = await openAgain(players, bidder);
  await assertPresence(back, { gone: [], inGame: true });
  await makeOneBid(back);
  console.log(`the game waited for ${bidder.name} while disconnected`);
  return back;
}

// Dropping out is shown to the others, before the game and during it.
async function assertConnectionsShown(browser) {
  const joined = await joinPlayers(browser);
  const [host, dropper] = joined;
  await assertPresence(joined, { gone: [], inGame: false });
  const others = await closePage(joined, dropper);
  await assertPresence(others, { gone: [dropper.name], inGame: false });
  await assertStartRefused(host, dropper.name);
  const back = await openAgain(joined, dropper);
  await assertPresence(back, { gone: [], inGame: false });
  console.log(`${dropper.name} was shown as disconnected in the lobby`);
  await startGame(back);
  await assertPresence(back, { gone: [], inGame: true });
  const players = await assertGameWaits(back);
  await Promise.all(players.map((p) => p.context.close()));
}

// ---- Tabs ----

// Keeps hold of each socket the app opens, so that a check can drop one.
const trackSockets = () => {
  window.openedSockets = [];
  window.WebSocket = class extends window.WebSocket {
    constructor(...args) {
      super(...args);
      window.openedSockets.push(this);
    }
  };
};

async function openTab(context) {
  const page = await context.newPage();
  page.setDefaultTimeout(TIMEOUT_MS);
  const sent = [];
  return { page, sent, messages: recordMessages(page, sent) };
}

// ---- Rejoining ----

const screenOf = async (page) => JSON.stringify(await snapshot(page));

const shows = (page, text) =>
  eventually(async () => (await snapshot(page)).text.includes(text));

// Waits for the page to look exactly as it did before the player left.
async function assertRestored(player, before, how) {
  if (!(await eventually(async () => (await screenOf(player.page)) === before))) {
    throw await failure(
      [player],
      `the same screen after it ${how}`,
      `it differs from this one: ${JSON.parse(before).text}`
    );
  }
}

// Each way of leaving resolves to the player as they are afterwards.
async function reload(player) {
  const before = await screenOf(player.page);
  await player.page.reload();
  await assertRestored(player, before, "reloaded");
  return player;
}

async function closeAndReopen(player) {
  const before = await screenOf(player.page);
  await player.page.close();
  const reopened = { ...player, ...(await openTab(player.context)) };
  await reopened.page.goto(APP_URL);
  await assertRestored(reopened, before, "closed the page and opened it again");
  return reopened;
}

async function dropSocket(player) {
  const before = await screenOf(player.page);
  await player.page.evaluate(() => window.openedSockets.at(-1).close());
  if (!(await shows(player.page, "Connection lost"))) {
    throw await failure([player], "a lost connection notice", "none appeared");
  }
  await assertRestored(player, before, "lost its socket");
  return player;
}

async function openSecondTab(player) {
  const before = await screenOf(player.page);
  const newer = { ...player, ...(await openTab(player.context)) };
  await newer.page.goto(APP_URL);
  await assertRestored(newer, before, "was opened in a second tab");
  if (!(await shows(player.page, "opened in another tab"))) {
    throw await failure([player], "to be told it was replaced", "it was not");
  }
  // The old tab must not reconnect and take the seat back.
  await sleep(SETTLE_MS);
  await assertRestored(newer, before, "had its old tab left open");
  if (!(await shows(player.page, "opened in another tab"))) {
    throw await failure([player], "to stay replaced", "it came back");
  }
  await player.page.close();
  return newer;
}

const replacing = (players, player) =>
  players.map((other) => (other.name === player.name ? player : other));

async function rejoin(players, { leave, seat }) {
  const player = await leave(players[seat]);
  console.log(`${player.name} rejoined (${leave.name})`);
  const updated = replacing(players, player);
  await assertNoErrors(updated);
  return updated;
}

// One of these runs each time the game is found in the middle of a trick.
const MID_TRICK_REJOINS = [
  { leave: reload, seat: 0 },
  { leave: closeAndReopen, seat: 1 },
  { leave: dropSocket, seat: 2 },
  { leave: openSecondTab, seat: 3 },
];

// Each of these runs with one player confirmed and three still to, first for
// the one who has and then for one who has not.
const PAUSED_REJOINS = [
  { leave: reload, phase: "waitConfirm" },
  { leave: closeAndReopen, phase: "confirm" },
  { leave: dropSocket, phase: "waitConfirm" },
  { leave: openSecondTab, phase: "confirm" },
];

// Rejoining during the pause must restore the screen, the player's own
// confirmation included, without dealing or forgetting anyone else's.
async function rejoinPaused(players, { leave, phase }) {
  const views = await snapshots(players);
  const seat = views.findIndex((view) => phaseOf(view) === phase);
  const updated = await rejoin(players, { leave, seat });
  await assertRoundOnShow(updated);
  return updated;
}

const isMidTrick = async ([{ page }]) => {
  const { table } = await snapshot(page);
  return table.length > 0 && table.length < PLAYER_NAMES.length;
};

async function assertBadTokenDiscarded(browser) {
  const context = await browser.newContext();
  const { page, messages } = await openTab(context);
  const player = { name: "stranger", page, messages };
  const storedToken = () =>
    page.evaluate((key) => window.localStorage.getItem(key), TOKEN_KEY);

  await page.goto(APP_URL);
  await page.waitForSelector("#player-name");
  await page.evaluate(
    (key) => window.localStorage.setItem(key, "not-a-token"),
    TOKEN_KEY
  );
  await page.reload();
  await page.waitForSelector("#player-name");
  const replaced = await eventually(
    async () => (await storedToken()) !== "not-a-token"
  );
  if (!replaced || !(await storedToken())) {
    throw await failure([player], "a bad token to be replaced", "it was not");
  }
  await assertNoErrors([player]);
  console.log("a bad token led to the sign-in screen");
  await context.close();
}

// ---- Game ----

// Runs whichever rejoin check the latest move has set up, if any.
async function runRejoins({ players, rejoins, paused }, outcome) {
  if (outcome.kind !== "moved") return { players, rejoins, paused };
  if (outcome.phase === "confirm" && outcome.pending === 4) {
    const updated = await paused.reduce(
      async (previous, check) => rejoinPaused(await previous, check),
      players
    );
    return { players: updated, rejoins, paused: [] };
  }
  const [next, ...later] = rejoins;
  if (next === undefined || !(await isMidTrick(players))) {
    return { players, rejoins, paused };
  }
  return { players: await rejoin(players, next), rejoins: later, paused };
}

// Gives each player a turn, in order, checking rejoins between turns. Stops at
// the first failure.
const takeTurns = (game) =>
  PLAYER_NAMES.reduce(async (previous, _name, seat) => {
    const { outcomes, ...state } = await previous;
    const outcome = await nextMove(state.players[seat], state.players);
    return {
      ...(await runRejoins(state, outcome)),
      outcomes: [...outcomes, outcome],
    };
  }, Promise.resolve({ ...game, outcomes: [] }));

// The first score column belongs to seats one and three, the second to two and
// four.
const winnerLine = (column) => {
  const [first, third] = SEATING.filter((_name, seat) => seat % 2 === column);
  return `${first} and ${third} win!`;
};

async function assertFinalScores(players, outcomes) {
  const scores = outcomes.map((outcome) => outcome.scores.join(" to "));
  if (new Set(scores).size !== 1) {
    throw await failure(
      players,
      "all four players to see the same score",
      `they see ${scores.join(" / ")}`
    );
  }
  const [odds, evens] = outcomes[0].scores;
  if (Math.max(odds, evens) < WINNING_SCORE || odds === evens) {
    throw await failure(
      players,
      `one team to be ahead with at least ${WINNING_SCORE} when the game is over`,
      `the score is ${scores[0]}`
    );
  }
  const expected = winnerLine(odds > evens ? 0 : 1);
  const named = outcomes.map((outcome) => outcome.winner);
  if (named.some((winner) => winner !== expected)) {
    throw await failure(
      players,
      `all four players to see "${expected}"`,
      `they see ${named.map((winner) => `"${winner}"`).join(" / ")}`
    );
  }
  return `${scores[0]}, ${expected}`;
}

// Plays until all four players see the game is over.
async function playGame(game, moves = 0, lastMoveAt = Date.now()) {
  const { players, outcomes, rejoins, paused } = await takeTurns(game);
  await assertNoErrors(players);

  if (outcomes.every((outcome) => outcome.kind === "gameOver")) {
    const unrun = rejoins.length + paused.length;
    if (unrun > 0) {
      throw await failure(
        players,
        "every rejoin check to have run",
        `${unrun} never did`
      );
    }
    // The last trick stays alongside the result, even after rejoining.
    await assertRoundOnShow(players);
    const score = await assertFinalScores(players, outcomes);
    await playAgain(players, outcomes[0]);
    return score;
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
  return playGame(
    { players, rejoins, paused },
    moves + moved,
    moved ? Date.now() : lastMoveAt
  );
}

// ---- Setup ----

async function signIn(player, name, roomId) {
  const { page } = player;
  await page.goto(APP_URL);
  await page.waitForSelector("#player-name");
  await assertFitsPhone(player);
  await page.fill("#player-name", name);
  await page.click("#submit-player-name");
  await page.waitForSelector("#create-room");
  await assertFitsPhone(player);

  if (roomId) {
    await page.fill('input[name="room-id"]', roomId);
    await page.click("#join-room");
  } else {
    await page.click("#create-room");
  }
  return page.locator("#room-id").innerText();
}

// Each player has a browser context of their own: tabs of one context share
// the stored token, so would all be the same player.
async function joinPlayer(browser, name, roomId) {
  const context = await browser.newContext({ viewport: screenFor(name) });
  await context.addInitScript(trackSockets);
  const player = { name, context, ...(await openTab(context)) };
  try {
    return { player, roomId: await signIn(player, name, roomId) };
  } catch (error) {
    const expected = `to ${roomId ? "join" : "create"} a room at ${APP_URL}`;
    throw await failure([player], expected, `it failed: ${reasonOf(error)}`);
  }
}

async function joinPlayers(browser) {
  const [hostName, ...guestNames] = PLAYER_NAMES;
  const host = await joinPlayer(browser, hostName);
  const guests = await guestNames.reduce(
    async (previous, name) => [
      ...(await previous),
      (await joinPlayer(browser, name, host.roomId)).player,
    ],
    Promise.resolve([])
  );
  return [host.player, ...guests];
}

// Before the game starts, rejoining must keep the room and the seating.
const LOBBY_REJOINS = [
  { leave: reload, seat: 0 },
  { leave: closeAndReopen, seat: 2 },
];

async function runTest(browser) {
  await assertBadTokenDiscarded(browser);
  await assertPlayingAlone(browser);
  await assertPlayingAsPartners(browser);
  await assertLeaving(browser);
  await assertConnectionsShown(browser);
  // The rejoins must restore the swapped seats.
  const players = await LOBBY_REJOINS.reduce(
    async (previous, check) => rejoin(await previous, check),
    joinPlayers(browser).then(swapSeats)
  );
  await assertSeated(players, SEATING);
  const [host] = players;
  await sendAndSync(host, players, "started the game", () =>
    host.page.click("#start-game")
  );
  await assertNoErrors(players);
  await assertPlayingFromSeats(players);
  const roomId = await host.page.locator("#room-id").innerText();
  await assertLateJoinerHasNoSeat(browser, roomId);
  return playGame({
    players,
    rejoins: MID_TRICK_REJOINS,
    paused: PAUSED_REJOINS,
  });
}

async function main() {
  const browser = await playwright.chromium.launch({ headless: HEADLESS });
  try {
    const score = await runTest(browser);
    const { State, Resumed } = privacy.checked;
    if (State === 0 || Resumed === 0) {
      throw new TestFailure("no game states were checked for other cards");
    }
    const unseen = ACTIONS.filter((id) => !onPhones.actions.has(id));
    const { actions, ...counts } = onPhones;
    if (Object.values(counts).includes(0) || unseen.length > 0) {
      throw new TestFailure(
        `the phone layout was not checked: ${JSON.stringify(counts)}, ` +
          `never saw: ${unseen.join(", ")}`
      );
    }
    console.log(
      `checked ${actions.size} actions, ${counts.tables} tables and ` +
        "the card values on phones"
    );
    console.log(
      `checked ${onPhones.largestHands} hands of ${LARGEST_HAND} and ` +
        `${onPhones.confirmations} confirmations on phones`
    );
    console.log(
      `checked ${State} State and ${Resumed} Resumed messages for other cards`
    );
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
