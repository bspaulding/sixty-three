// Pure checks that a message from the server tells its receiver no more than
// they may know: their own cards and the ones played.

const HIDDEN_FIELDS = ["kitty", "discarded", "g"];
const CARD_TAGS = ["FaceCard", "Joker"];

const stateOf = (message) =>
  ({
    State: () => message.payload,
    Resumed: () => message.payload.state,
  })[message.type]?.() ?? null;

// The connection id a socket speaks for once it has received the message.
const identityAfter = (connId, message) =>
  ({
    IdentifyConnection: () => message.payload,
    Resumed: () => message.payload.connId,
  })[message.type]?.() ?? connId;

// Every card anywhere inside a value, each as a comparable string.
const cardsIn = (value) => {
  if (value === null || typeof value !== "object") return [];
  return CARD_TAGS.includes(value.tag)
    ? [`${value.tag} ${(value.contents ?? []).join(" ")}`.trim()]
    : Object.values(value).flatMap(cardsIn);
};

// Describes what the message gives away to the connection that received it.
const leaksIn = (connId, message) => {
  const state = stateOf(message);
  const seat = state?.playersByConnId[connId];
  const hands = state?.hands ?? [];
  const allowed = new Set(
    cardsIn([
      hands.filter(([player]) => player === seat),
      state?.tricks,
      state?.cardsInPlay,
      state?.firstCardPlayed,
    ])
  );
  return [
    ...hands
      .filter(([player]) => player !== seat)
      .map(([player]) => `the hand of ${player}`),
    ...HIDDEN_FIELDS.filter((field) => state && field in state).map(
      (field) => `the ${field} field`
    ),
    ...cardsIn(message)
      .filter((card) => !allowed.has(card))
      .map((card) => `the card ${card}`),
  ];
};

module.exports = { stateOf, identityAfter, leaksIn };
