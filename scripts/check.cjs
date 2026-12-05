const assert = require("node:assert/strict");
const vm = require("node:vm");
const fs = require("node:fs");
const context = { console, setTimeout, clearTimeout };
vm.runInNewContext(fs.readFileSync(require("node:path").join(__dirname, "../.checks.js"), "utf8"), context);
const { Elm } = context;
const app = Elm.Checks.init();
app.ports.results.subscribe((results) => {
  for (const { name, passed } of results) {
    assert.ok(passed, name);
    console.log(`✓ ${name}`);
  }
  console.log(`${results.length} checks passed.`);
});
