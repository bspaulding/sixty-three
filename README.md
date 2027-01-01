Sixty Three
===========

From [Wikipedia](https://en.wikipedia.org/wiki/Sixty-three_(card_game))

> Sixty-three is a card game...named after the number of points which can be taken in a hand.

This is a web application implementation of the game that can be played online.

Development
===========

The backend is written in Haskell, using Stack for dependency management. You'll want to install [ghcup](haskell.org/ghcup), and then `stack build` in the `backend` directory.

The frontend is written in [Elm](elm-lang.org). You will need [nodejs](nodejs.org) installed and should `npm ci && npm start` (Vite dev server on port 3001; it connects to the backend on port 3000) in the `frontend` directory.

Seats that no person holds are played by the computer, which waits a second before each move. Set `CPU_DELAY_MS` to change that.

A player who loses their connection is shown as disconnected after three seconds, and the game waits for them. Set `DISCONNECT_NOTICE_MS` to change that delay.

There are also some acceptance tests written using JavaScript in the `browser-automation` directory. `npm ci && node index.js` in there to run those.
