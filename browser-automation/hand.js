// Driving and checking the paged hand through the browser.

const isShown = (page, cardId) => page.locator(`#${cardId}`).isVisible();

// Turns pages in one direction until the card shows or there are no more.
async function turnTo(page, cardId, direction) {
  if (await isShown(page, cardId)) return true;
  if ((await page.locator(`#${direction}-cards`).count()) === 0) return false;
  await page.click(`#${direction}-cards`);
  await nextFrame(page);
  return turnTo(page, cardId, direction);
}

async function showCard(page, cardId) {
  const shown =
    (await turnTo(page, cardId, "previous")) ||
    (await turnTo(page, cardId, "next"));
  if (!shown) throw new Error(`no page of the hand shows ${cardId}`);
}

const tapCard = async (page, cardId) => {
  await showCard(page, cardId);
  await page.click(`#${cardId}`);
  await nextFrame(page);
};

const nextFrame = (page) =>
  page.evaluate(
    () =>
      new Promise((resolve) =>
        requestAnimationFrame(() => requestAnimationFrame(resolve))
      )
  );

const scrollsSideways = async (page) => {
  const width = await page.evaluate(
    () => document.documentElement.scrollWidth
  );
  return width > page.viewportSize().width;
};

// Whether the element can be seen and tapped where the page now stands.
const isInReach = (page, selector) =>
  page.evaluate((selector) => {
    const element = document.querySelector(selector);
    if (!element) return false;
    const { left, right, top, bottom, width, height } =
      element.getBoundingClientRect();
    const onScreen =
      left >= 0 &&
      top >= 0 &&
      right <= document.documentElement.clientWidth &&
      bottom <= window.innerHeight;
    const hit = document.elementFromPoint(left + width / 2, top + height / 2);
    return onScreen && element.contains(hit);
  }, selector);

// Goes through the hand page by page from the first, and resolves to the cards
// that could not be seen and tapped without scrolling, plus any page which made
// the screen scroll sideways.
async function unreachableCards(page, cardIds) {
  await page.evaluate(() => window.scrollTo(0, 0));
  await showCard(page, cardIds[0]);
  const visit = async (remaining, problems) => {
    const shown = await page
      .locator(".hand-page:not(.offstage) .card")
      .evaluateAll((cards) => cards.map((card) => card.id));
    const reached = await Promise.all(
      shown.map((id) => isInReach(page, `#${id}`))
    );
    const found = [
      ...problems,
      ...shown.filter((_id, index) => !reached[index]),
      ...((await scrollsSideways(page)) ? ["a page that scrolls sideways"] : []),
    ];
    const left = remaining.filter((id) => !shown.includes(id));
    if ((await page.locator("#next-cards").count()) === 0) {
      return [...found, ...left];
    }
    await page.click("#next-cards");
    await nextFrame(page);
    return visit(left, found);
  };
  return visit(cardIds, []);
}

module.exports = {
  showCard,
  tapCard,
  nextFrame,
  scrollsSideways,
  isInReach,
  unreachableCards,
};
