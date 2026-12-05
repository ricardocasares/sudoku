# Ninefold

A quiet, responsive Sudoku game built in Elm with [elmcn](https://github.com/ricardocasares/elmcn), Vite, and Tailwind CSS v4. The official elmcn starter and its Button, Badge, and Progress components are included as editable source.

```sh
bun install
bun run dev
```

Open the local URL printed by Vite. `bun run build` creates the static production app in `dist/`. `bun run preview` serves that build.

## Play

Select a square and tap a number on the keypad. Hold any number to switch between number entry and pencil notes. Arrow keys move around the board; 1–9 enter numbers; N or 0 toggles pencil marks; Backspace/Delete erases; Z or Cmd/Ctrl+Z undoes. A new puzzle or difficulty change asks before replacing the current puzzle.

Progress is saved locally in this browser, with no account or server. Ninefold is an installable PWA: after the first visit a service worker caches the app, so it loads and plays offline. New versions install automatically on the next online visit. Notes survive reloads; undo history lasts for the current session. A finished puzzle is replaced by a new one on the next visit. Difficulty controls clue density, not a human-solving technique rating. Every generated puzzle is checked for exactly one solution.

## Icons

App icons in `public/` are generated from `public/favicon.svg` with `bun run icons` (see `pwa-assets.config.ts`).

## Checks

- `bun run test`: [elm-test](https://github.com/elm-explorations/test) suites in `tests/`. `SudokuTest` checks generated puzzles against an independent solver and covers the rules, undo, and saves; `MainTest` covers keypad gestures, the new-game prompt, and winning.
- `bun run check`: generated interop types and TypeScript validation.
- `bun run build`: optimized Elm and production assets.

## Code

- `src/Sudoku.elm`: the game. An opaque `Puzzle` holds every square with its answer, the undo history, and the difficulty. Each square is a clue, an inked digit, or pencil notes, so clues always match the solution, cannot be edited, and a square never holds a digit and notes at once. Whether the puzzle is solved is computed, never stored. Edits that break a rule leave the puzzle unchanged.
- `src/Main.elm`: the interface: selection, pen or pencil, press-and-hold on the keypad, the new-game prompt, and the theme.
- `src/main.ts`: browser storage and input cleanup.

The generator shuffles a valid grid and removes clues only while the puzzle keeps exactly one solution.
