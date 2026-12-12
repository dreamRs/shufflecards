// Browser tests for the Shiny binding.
// Usage (from srcjs/): node test/test-shiny.mjs   (needs R, shiny, pkgload and Chrome)
import { spawn } from "node:child_process";
import { chromium } from "playwright-core";
import assert from "node:assert/strict";
import { fileURLToPath } from "node:url";
import path from "node:path";

const here = path.dirname(fileURLToPath(import.meta.url));
const pkgPath = path.resolve(here, "../..");
const port = 8000 + Math.floor(Math.random() * 1000);
const bsVersion = process.env.SC_BS || "3";
const chromePath = process.env.CHROME_PATH || "/usr/bin/google-chrome";

const app = spawn(
  "Rscript",
  ["-e", `shiny::runApp('${path.join(here, "app.R")}', port = ${port}, launch.browser = FALSE)`],
  { env: { ...process.env, SHUFFLECARDS_PATH: pkgPath, SC_BS: bsVersion }, stdio: ["ignore", "pipe", "pipe"] }
);
let appLog = "";
app.stdout.on("data", (d) => (appLog += d));
app.stderr.on("data", (d) => (appLog += d));

const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
let passed = 0;
async function check(name, fn) {
  try {
    await fn();
    passed++;
    console.log("  ok -", name);
  } catch (e) {
    console.log("  FAIL -", name);
    throw e;
  }
}

let browser;
try {
  // wait for the app
  for (let i = 0; i < 60; i++) {
    try {
      const res = await fetch(`http://127.0.0.1:${port}`);
      if (res.ok) break;
    } catch (e) {}
    await sleep(500);
  }

  browser = await chromium.launch({ executablePath: chromePath, args: ["--no-sandbox"] });
  const page = await browser.newPage({ viewport: { width: 1200, height: 900 } });
  const errors = [];
  page.on("pageerror", (e) => errors.push(e.message));
  page.on("console", (m) => m.type() === "error" && !/Failed to load resource/.test(m.text()) && errors.push(m.text()));
  page.on("response", (r) => r.status() >= 400 && !/favicon/.test(r.url()) && errors.push(r.status() + " " + r.url()));

  await page.goto(`http://127.0.0.1:${port}`);
  await page.waitForFunction(() => window.Shiny && window.Shiny.shinyapp && window.Shiny.shinyapp.isConnected());
  await sleep(1000);

  const order = (id) =>
    page.evaluate(
      (id) => window.ShuffleCards.get(id).shuffle.sortedItems.map((i) => i.element.id),
      id
    );
  const visible = (id) => page.evaluate((id) => window.ShuffleCards.get(id).shuffle.visibleItems, id);
  const click = async (id) => {
    await page.click("#" + id);
    await sleep(700); // shuffle animation
  };
  const state = () => page.textContent("#state");

  console.log(`Shiny binding (Bootstrap ${bsVersion})`);

  await check("two independent grids are initialized", async () => {
    assert.deepEqual(await order("grid1"), ["c1", "c2", "c3", "c4"]);
    assert.deepEqual(await order("grid2"), ["c21", "c22"]);
    assert.match(await state(), /g1: int 4/);
    assert.match(await state(), /g2: int 2/);
  });

  await check("server commands target the right grid", async () => {
    await click("sort2");
    assert.deepEqual(await order("grid2"), ["c22", "c21"]);
    assert.deepEqual(await order("grid1"), ["c1", "c2", "c3", "c4"]);
  });

  await check("numeric sort, cards without attributes sorted last", async () => {
    await click("sort1");
    assert.deepEqual(await order("grid1"), ["c2", "c3", "c1", "c4"]);
  });

  await check("multi-keys sort in decreasing order", async () => {
    await click("sortmulti");
    assert.deepEqual(await order("grid1"), ["c2", "c1", "c3", "c4"]);
  });

  await check("filter with no group hides everything and shows no_card", async () => {
    await click("filter_none");
    assert.equal(await visible("grid1"), 0);
    assert.equal(await page.isVisible("#grid1-nodata"), true);
    assert.match(await state(), /g1: int 0/);
  });

  await check("filter_cards_reset shows all cards", async () => {
    await click("filter_reset");
    assert.equal(await visible("grid1"), 4);
    assert.equal(await page.isVisible("#grid1-nodata"), false);
  });

  await check("filter by group", async () => {
    await click("filter_a");
    assert.deepEqual((await order("grid1")).sort(), ["c1", "c3"]);
  });

  await check("update_card: attribute, title (created) and groups", async () => {
    await click("update");
    assert.equal(await page.textContent("#c4 .sc-title"), "Title 4");
    // c4 is now in group 'a' and visible with the current filter
    assert.equal(await visible("grid1"), 3);
    // last sort (grp, val desc) re-applied: c4 has no 'grp' -> last
    assert.deepEqual(await order("grid1"), ["c1", "c3", "c4"]);
    // new numeric attribute recorded
    const isnum = await page.getAttribute("#c4", "data-sc-isnum");
    assert.deepEqual(JSON.parse(isnum), ["val"]);
  });

  await check("add_card without id, with a Shiny output inside", async () => {
    await click("add");
    await sleep(500);
    const ids = await order("grid1");
    assert.equal(ids.length, 4);
    const added = ids.find((id) => id.startsWith("grid1-card-"));
    assert.ok(added, "added card is in the grid: " + ids);
    assert.equal(await page.textContent("#added_out"), "rendered");
  });

  await check("close button removes only its card", async () => {
    await page.click("#c3 .sc-remove");
    await sleep(700);
    assert.equal(await page.$("#c3"), null);
    assert.deepEqual(await order("grid2"), ["c22", "c21"]);
  });

  await check("close button works on added cards", async () => {
    const added = (await order("grid1")).find((id) => id.startsWith("grid1-card-"));
    await page.click("#" + added + " .sc-remove");
    await sleep(700);
    assert.equal(await page.$("#" + added), null);
  });

  await check("remove_card", async () => {
    await click("filter_reset");
    await click("remove");
    assert.equal(await page.$("#c2"), null);
    assert.deepEqual((await order("grid1")).sort(), ["c1", "c4"]);
  });

  await check("filter_cards with a named logical vector", async () => {
    await click("filter_custom");
    assert.deepEqual((await order("grid1")).sort(), ["c1", "c4"]);
    assert.match(await state(), /g1: int 2/);
  });

  await check("no global .close / .card CSS rules from shufflecards", async () => {
    const offending = await page.evaluate(() => {
      const out = [];
      for (const sheet of document.styleSheets) {
        if (!sheet.href || !/shufflecards|css-playing-cards/.test(sheet.href)) continue;
        for (const rule of sheet.cssRules) {
          if (rule.selectorText && /\.(close|card)\b(?!-)/.test(rule.selectorText)) out.push(rule.selectorText);
        }
      }
      return out;
    });
    assert.deepEqual(offending, []);
  });

  await check("no JavaScript error", async () => {
    assert.deepEqual(errors, []);
  });

  console.log(`${passed} checks passed`);
} catch (e) {
  console.error(e);
  console.error("---- app log ----\n" + appLog);
  process.exitCode = 1;
} finally {
  if (browser) await browser.close();
  app.kill();
}
