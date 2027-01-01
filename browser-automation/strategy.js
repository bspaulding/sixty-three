// Pure card-playing decisions for the acceptance test bot.

const HAND_SIZE = 6;
// Cards each player is dealt; the rest go to the kitty.
const DEALT_SIZE = 12;
const SUITS = ["hearts", "diamonds", "clubs", "spades"];
const OPPOSITE_SUIT = {
  hearts: "diamonds",
  diamonds: "hearts",
  clubs: "spades",
  spades: "clubs",
};
// Trump ranks worth no points, which the server allows us to discard.
const POINTLESS_FACES = ["three", "four", "six", "seven", "eight", "queen"];

const randomSuit = () => SUITS[Math.floor(Math.random() * SUITS.length)];

const isTrump = (trump) => (cardId) =>
  cardId === "joker" ||
  cardId.includes(trump) ||
  cardId === `facecard-${OPPOSITE_SUIT[trump]}-five`;

const isPointlessTrump = (trump) => (cardId) =>
  POINTLESS_FACES.some((face) => cardId === `facecard-${trump}-${face}`);

// The joker may only be passed by a player who also holds the ace.
const passableCards = (trump, hand) =>
  hand.includes(`facecard-${trump}-ace`)
    ? hand
    : hand.filter((cardId) => cardId !== "joker");

// Decides how a player holding more than six cards gets rid of the extras:
// non-trump first, then pass excess trump if the partner has room for them,
// otherwise discard pointless trump first so cards don't bounce between
// partners forever.
const chooseShedding = (trump, hand, partnerHand) => {
  const excess = hand.length - HAND_SIZE;
  const nonTrump = hand.filter((cardId) => !isTrump(trump)(cardId));
  if (nonTrump.length > 0) {
    return { kind: "discard", cards: nonTrump.slice(0, excess) };
  }

  const partnerHasRoom =
    partnerHand.filter(isTrump(trump)).length + excess <= HAND_SIZE;
  const pointless = hand.filter(isPointlessTrump(trump));
  if (!partnerHasRoom && pointless.length > 0) {
    return { kind: "discard", cards: pointless.slice(0, excess) };
  }

  return { kind: "pass", cards: passableCards(trump, hand).slice(0, excess) };
};

// Playing trump whenever possible satisfies both "lead trump on the first
// trick" and "follow a trump lead".
const chooseCardToPlay = (trump, hand) => hand.find(isTrump(trump)) ?? hand[0];

module.exports = {
  HAND_SIZE,
  DEALT_SIZE,
  randomSuit,
  chooseShedding,
  chooseCardToPlay,
};
