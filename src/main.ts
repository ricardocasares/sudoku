import { Elm } from "./Main.elm";

const storageKey = "ninefold.game.v1";
const root = document.documentElement;
const savedTheme = root.dataset.theme;
const theme = savedTheme === "light" || savedTheme === "dark" ? savedTheme : "system";

const themeColor = document.querySelector<HTMLMetaElement>('meta[name="theme-color"]');
const colorScheme = document.querySelector<HTMLMetaElement>('meta[name="color-scheme"]');
const syncBrowserTheme = () => {
  const styles = getComputedStyle(root);
  if (themeColor) themeColor.content = styles.getPropertyValue("--background").trim();
  if (colorScheme) colorScheme.content = styles.colorScheme;
};
syncBrowserTheme();
matchMedia("(prefers-color-scheme: dark)").addEventListener("change", syncBrowserTheme);

let saved: string | null = null;
try { saved = localStorage.getItem(storageKey); } catch { /* Elm reports a failed save. */ }
const app = Elm.Main.init({
  node: document.getElementById("app"),
  flags: { seed: crypto.getRandomValues(new Uint32Array(1))[0] % 1000000, saved, theme },
});
app.ports.interopFromElm.subscribe((message) => {
  if (message.tag === "SaveGame") {
    try { localStorage.setItem(storageKey, message.data); }
    catch { app.ports.interopToElm.send({ tag: "StorageError", message: "Saving is unavailable in this browser. Keep this tab open to preserve your game." }); }
  } else if (message.tag === "SetTheme") {
    root.dataset.theme = message.data;
    syncBrowserTheme();
    try { localStorage.setItem("ninefold.theme", message.data); } catch { /* The theme still applies for this session. */ }
  }
});

// Elm renders the cell value; clear any text inserted directly into the input.
document.addEventListener("input", (event) => {
  if (event.target instanceof HTMLInputElement && event.target.matches(".cell input")) {
    event.target.value = "";
  }
});
