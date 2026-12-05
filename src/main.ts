import { Elm, type Flags, type FromElm } from "./Main.elm";

type Theme = NonNullable<Flags["theme"]>;

const GAME_KEY = "ninefold.game.v1";
const THEME_KEY = "ninefold.theme";
const SAVE_FAILED =
  "Saving is unavailable in this browser. Keep this tab open to preserve your game.";

const root = document.documentElement;

// Storage can be blocked (private browsing, strict settings). Reads fall back to
// nothing, and writes report whether they worked.
const read = (key: string): string | null => {
  try {
    return localStorage.getItem(key);
  } catch {
    return null;
  }
};

const write = (key: string, value: string): boolean => {
  try {
    localStorage.setItem(key, value);
    return true;
  } catch {
    return false;
  }
};

const toTheme = (value: string | undefined): Theme =>
  value === "light" || value === "dark" ? value : "system";

const randomSeed = (): number =>
  crypto.getRandomValues(new Uint32Array(1))[0] % 1_000_000;

// iOS Safari colours the status bar and toolbar areas from the page background
// once, at load. Afterwards it only follows this tag, so keep it in step.
const themeColor = document.querySelector<HTMLMetaElement>(
  'meta[name="theme-color"]',
);

const paintBrowserBars = (): void => {
  if (themeColor) themeColor.content = getComputedStyle(root).backgroundColor;
};

const unhandled = (message: never): never => {
  throw new Error(`Unhandled message from Elm: ${JSON.stringify(message)}`);
};

// index.html sets data-theme from storage before the page paints.
const app = Elm.Main.init({
  node: document.getElementById("app"),
  flags: {
    seed: randomSeed(),
    saved: read(GAME_KEY),
    theme: toTheme(root.dataset.theme),
  },
});

const handle = (message: FromElm): void => {
  switch (message.tag) {
    case "SaveGame":
      if (!write(GAME_KEY, message.data)) {
        app.ports.interopToElm.send({
          tag: "StorageError",
          message: SAVE_FAILED,
        });
      }
      return;

    case "SetTheme":
      // main.css picks the colours, background, and color-scheme from data-theme.
      root.dataset.theme = message.data;
      paintBrowserBars();
      // If this fails, the theme still applies for this session.
      write(THEME_KEY, message.data);
      return;

    default:
      return unhandled(message);
  }
};

paintBrowserBars();
matchMedia("(prefers-color-scheme: dark)").addEventListener(
  "change",
  paintBrowserBars,
);
app.ports.interopFromElm.subscribe(handle);

// Elm renders each square's value itself, so clear anything typed into the input.
document.addEventListener("input", (event) => {
  if (
    event.target instanceof HTMLInputElement &&
    event.target.matches(".cell input")
  ) {
    event.target.value = "";
  }
});
