# Red Tetris V3 — Elm & Haskell Edition

[`cepalle/red-tetris-react-ts`](https://github.com/cepalle/red-tetris-react-ts) rewritten from scratch in functional languages: an **Elm** client and a **Haskell** server. Same game, same retro space-arcade look, same rules down to the last wall kick.

## What's New in V3

- **Haskell server** (GHC 9.10, Warp, WebSockets, STM). The whole game is pure code: one player's board is a state machine in `Engine`, a room is another in `Room`, and only `Hub` and `Server` touch the outside world.
- **Elm client** (0.19), 25 kB gzipped, with no other dependency than a small `runtime.js` for what Elm can't reach (WebSocket, Web Audio, storage).
- **Checked against V2**: 4,875 recorded moves, 266 tricky positions and 100 bot decisions from the TypeScript engine are replayed by the Haskell tests, square by square.
- **Lighter network**: the server sends what a player can see rather than its whole state, and a slow connection skips frames instead of falling behind.

A few things behave better than in V2:

- A battle is won when the last opponent leaves, instead of going on alone.
- "LEVEL UP" is announced; V2 always hid it behind the line clear that caused it.
- Giving an action a key that is already taken swaps the two keys.
- The board also fits the width of a phone.

## Game

- **Modes**: Battle Royale, Sprint 40L, Marathon.
- **Guideline engine**: 7-bag, SRS with 180° kicks, hold, five-piece queue, ghost, 500 ms lock delay (15 resets), T-Spins, combos, back-to-back, perfect clears.
- **Multiplayer**: garbage with telegraph and cancelling (clearable holes, V1 steel, or off), targeting, ground resizer, AI bots at four levels, room browser, chat, spectators, host controls, invitations by URL (`/#room[player]`).
- **Arcade**: synthesized Korobeiniki that speeds up in danger, sound effects, particles, starfield, CRT scanlines, configurable DAS / ARR / SDF and keys.

## Running It

With Docker alone:

```bash
docker build -t red-tetris-elm-haskell .
docker run --rm -p 4433:4433 red-tetris-elm-haskell      # http://localhost:4433
```

With Node, GHC 9.10 and cabal 3.14:

```bash
cd client && npm install && npm run build        # into client/dist
cd ../server && cabal run red-tetris             # http://localhost:4433
```

| Variable | Default | |
| --- | --- | --- |
| `PORT` | `4433` | Port to listen on |
| `CLIENT_DIR` | `../client/dist` | The built client |

## Tests

```bash
cd server && cabal test      # engine, V2 parity, rooms, and real WebSocket sessions
cd client && npm test        # input handling, settings, protocol, boards
```

The V2 recordings live in `server/test/fixtures`, along with the script that made them.

## Default Controls

| Key | Action |
| --- | --- |
| `ArrowLeft` / `ArrowRight` | Move left / right |
| `ArrowDown` | Soft drop |
| `Space` | Hard drop |
| `ArrowUp` / `X` | Rotate clockwise |
| `Z` | Rotate counterclockwise |
| `A` | Rotate 180° |
| `C` / `S` / `Shift` | Hold |

## Architecture

```
server/src/RedTetris/
  Piece  Rng  Board  Rules  Scoring    the vocabulary of the game
  Engine                               one player's game
  Bot                                  where a bot would like to put its piece
  Room                                 players, options, matches, garbage between players
  Protocol                             JSON messages
  Hub  Outbox  Server                  connections, room threads, HTTP

client/src/
  Protocol  Ports                      talking to the server and the browser
  Input  Sound  Effects  Settings      held keys, tones as data, particles, preferences
  Model  Main                          the application
  View/                                the screens
client/static/                         page, stylesheet, runtime.js
```

A room is a pure value in a transactional variable. Player requests and the ticks of the room's clock are STM transactions on it, which also hand the outcome to everyone inside. Rooms never wait for each other, nor for a slow client. Clients only send key actions; everything else is decided by the server.
