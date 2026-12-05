# Ninefold

A quiet, responsive Sudoku game built in Elm with [elmcn](https://github.com/ricardocasares/elmcn), Vite, and Tailwind CSS v4. The official elmcn starter and its Button, Badge, and Progress components are included as editable source.

```sh
npm install
npm run dev
```

Open the local URL printed by Vite. `npm run build` creates the static production app in `dist/`. `npm run preview` serves that build.

## Play

Select a square and tap a number on the keypad. Hold any number to switch between number entry and pencil notes. Arrow keys move around the board; 1–9 enter numbers; N or 0 toggles pencil marks; Backspace/Delete erases; Z or Cmd/Ctrl+Z undoes. Hints reveal one correct square. A new puzzle or difficulty change asks before replacing the current puzzle. Switching tabs pauses the game.

Progress is saved locally in this browser, with no account or server. Ninefold is an installable PWA: after the first visit a service worker caches the app, so it loads and plays offline. New versions install automatically on the next online visit. Notes and elapsed time survive reloads; undo history lasts for the current session. Difficulty controls clue density, not a human-solving technique rating. Every generated puzzle is checked for exactly one solution.

## Icons

App icons in `public/` are generated from `public/favicon.svg` with `npm run icons` (see `pwa-assets.config.ts`).

## Checks

- `npm test`: Elm engine and state-transition checks, including uniqueness, immutable clues, notes, undo, hints, pause, and save restoration.
- `npm run check`: generated interop types and TypeScript validation.
- `npm run build`: optimized Elm and production assets.

The generator transforms a valid grid and removes clues only when a uniqueness search succeeds. The game logic, keypad gestures, and interface live in `src/Main.elm`; `src/Sudoku.elm` owns the puzzle engine; `src/main.ts` handles browser storage and input cleanup.
