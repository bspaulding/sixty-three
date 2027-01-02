// Measuring whether a screen works on a phone.

// What a player presses to get on, which must not need scrolling to. A screen
// has only some of these at a time.
const ACTIONS = [
  "submit-player-name",
  "create-room",
  "join-room",
  "start-game",
  "submit-bid",
  "pass-bid",
  "select-trump-hearts",
  "select-trump-diamonds",
  "select-trump-clubs",
  "select-trump-spades",
  "discard-cards",
  "pass-cards",
  "confirm-play",
  "confirm-round",
  "play-again",
  "confirm-leave",
  "cancel-leave",
];

// The smallest a thumb can be relied on to hit, in CSS pixels.
const MIN_TARGET = 44;

// Reads the screen as it is first shown, before any scrolling. While a dialog
// is open only what is in it can be used. The hand's own cards overlap by
// design, and are checked card by card elsewhere.
const readLayout = (page) =>
  page.evaluate(
    ({ actions, minTarget }) => {
      window.scrollTo(0, 0);
      const root = document.querySelector(".modal-inner") ?? document.body;
      const isShown = (element) => element.getClientRects().length > 0;
      const nameOf = (element) =>
        element.id || element.textContent.trim() || element.className;
      const isOnTop = (element) => {
        const { left, right, top, bottom, width, height } =
          element.getBoundingClientRect();
        const hit = document.elementFromPoint(
          left + width / 2,
          top + height / 2
        );
        return (
          left >= 0 &&
          top >= 0 &&
          right <= document.documentElement.clientWidth &&
          bottom <= window.innerHeight &&
          element.contains(hit)
        );
      };
      const controls = [...root.querySelectorAll("button, input")].filter(
        (element) =>
          isShown(element) && !element.matches(".card, .hand-peek")
      );
      const offered = controls.filter(({ id }) => actions.includes(id));
      const dock = document.querySelector(".player-hand-view");
      const table = document.querySelector(".cards-in-play");
      const tableBottom = table
        ? Math.max(
            ...[...table.querySelectorAll("*")].map(
              (element) => element.getBoundingClientRect().bottom
            )
          )
        : 0;
      // Whether the card values button sits on a seat's card or name.
      const button = document.querySelector(".show-card-values");
      const covers = (one, other) =>
        one.left < other.right &&
        other.left < one.right &&
        one.top < other.bottom &&
        other.top < one.bottom;
      const crowded = Boolean(
        button &&
          [...document.querySelectorAll(".cards-in-play > div > div")].some(
            (element) =>
              covers(
                button.getBoundingClientRect(),
                element.getBoundingClientRect()
              )
          )
      );
      return {
        crowded,
        wide: document.documentElement.scrollWidth > window.innerWidth,
        small: controls
          .filter((element) => {
            const { width, height } = element.getBoundingClientRect();
            return width < minTarget || height < minTarget;
          })
          .map(nameOf),
        outOfReach: offered.filter((element) => !isOnTop(element)).map(nameOf),
        actions: offered.map(({ id }) => id),
        // How far the table runs on underneath the docked hand.
        hidden:
          dock && table
            ? Math.max(
                0,
                Math.round(tableBottom - dock.getBoundingClientRect().top)
              )
            : 0,
        table: Boolean(dock && table),
      };
    },
    { actions: ACTIONS, minTarget: MIN_TARGET }
  );

const problemsIn = ({ wide, small, outOfReach, hidden, crowded }) => [
  ...(crowded ? ["the card values button covers the table"] : []),
  ...(wide ? ["it scrolls sideways"] : []),
  ...(small.length > 0
    ? [`these are too small to tap: ${small.join(", ")}`]
    : []),
  ...(outOfReach.length > 0
    ? [`these need scrolling to: ${outOfReach.join(", ")}`]
    : []),
  ...(hidden > 0 ? [`the hand covers ${hidden}px of the table`] : []),
];

// Whether the open card values table can be read and closed: dark enough on its
// pale ground, and inside the screen.
const readCardValues = (page) =>
  page.evaluate(() => {
    const view = document.querySelector(".card-ranks-view");
    const dialog = document.querySelector(".modal-inner");
    const brightness = (color) =>
      color
        .match(/\d+/g)
        .slice(0, 3)
        .reduce((total, part) => total + Number(part), 0) / 3;
    const text = getComputedStyle(view.querySelector("td")).color;
    const ground = getComputedStyle(view).backgroundColor;
    const { left, top, right, bottom } = dialog.getBoundingClientRect();
    return {
      contrast: Math.abs(brightness(text) - brightness(ground)),
      onScreen:
        left >= 0 &&
        top >= 0 &&
        right <= window.innerWidth &&
        bottom <= window.innerHeight,
    };
  });

module.exports = { ACTIONS, readLayout, problemsIn, readCardValues };
