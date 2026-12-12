// Browser tests for static documents (htmlwidget, shuffle_container outside Shiny).
// Usage (from srcjs/): node test/test-static.mjs   (needs R, htmlwidgets, crosstalk, pkgload and Chrome)
import { execFileSync } from "node:child_process";
import { chromium } from "playwright-core";
import assert from "node:assert/strict";
import { fileURLToPath } from "node:url";
import { mkdtempSync } from "node:fs";
import { tmpdir } from "node:os";
import path from "node:path";

const here = path.dirname(fileURLToPath(import.meta.url));
const out = mkdtempSync(path.join(tmpdir(), "shufflecards-"));
const chromePath = process.env.CHROME_PATH || "/usr/bin/google-chrome";

execFileSync("Rscript", [path.join(here, "static.R")], {
  env: { ...process.env, SHUFFLECARDS_PATH: path.resolve(here, "../.."), SC_OUT: out },
  stdio: "inherit",
});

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

const browser = await chromium.launch({ executablePath: chromePath, args: ["--no-sandbox"] });
try {
  const page = await browser.newPage({ viewport: { width: 1200, height: 900 } });
  const errors = [];
  page.on("pageerror", (e) => errors.push(e.message));
  page.on("console", (m) => m.type() === "error" && errors.push(m.text()));
  const order = (id) =>
    page.evaluate((id) => window.ShuffleCards.get(id).shuffle.sortedItems.map((i) => i.element.id), id);

  // ---- htmlwidget -------------------------------------------------------------
  console.log("htmlwidget");
  await page.goto("file://" + path.join(out, "widget.html"));
  await sleep(800);

  await check("widget is rendered with its cards", async () => {
    assert.deepEqual(await order("wgrid"), ["k1", "k2", "k3", "k4", "k5", "k6"]);
    assert.equal(await page.isVisible("#wgrid-nodata"), false);
  });

  await check("JS options are evaluated (gutter_width function)", async () => {
    const t = await page.evaluate(() => typeof window.ShuffleCards.get("wgrid").shuffle.options.gutterWidth);
    assert.equal(t, "function");
  });

  await check("sort buttons", async () => {
    await page.click("#btn-asc");
    await sleep(600);
    assert.deepEqual(await order("wgrid"), ["k4", "k6", "k2", "k5", "k1", "k3"]);
    await page.click("#btn-desc");
    await sleep(600);
    assert.deepEqual(await order("wgrid"), ["k3", "k1", "k5", "k2", "k6", "k4"]);
    await page.click("#btn-random");
    await sleep(600);
    assert.equal((await order("wgrid")).length, 6);
  });

  await check("crosstalk filter", async () => {
    await page.check('input[type="checkbox"][value="red"]');
    await sleep(600);
    assert.deepEqual((await order("wgrid")).sort(), ["k1", "k3", "k5"]);
    await page.uncheck('input[type="checkbox"][value="red"]');
    await sleep(600);
    assert.equal((await order("wgrid")).length, 6);
  });

  await check("close button in a widget with explicit id", async () => {
    await page.click("#k1 .sc-remove");
    await sleep(600);
    assert.equal(await page.$("#k1"), null);
  });

  await check("close button in a widget without id", async () => {
    await page.click("#anon .sc-remove");
    await sleep(600);
    assert.equal(await page.$("#anon"), null);
  });

  await check("no JavaScript error (widget)", async () => {
    assert.deepEqual(errors, []);
  });

  // ---- static shuffle_container --------------------------------------------------
  console.log("shuffle_container in a static page");
  await page.goto("file://" + path.join(out, "container.html"));
  await sleep(800);

  await check("bootstrap grid: 3 cards of width 4 per row, aligned on columns", async () => {
    const pos = await page.evaluate(() => {
      const c = document.getElementById("bsgrid").getBoundingClientRect();
      return ["b1", "b2", "b3", "b4"].map((id) => {
        const r = document.getElementById(id).getBoundingClientRect();
        return [Math.round(r.left - c.left), Math.round(r.top - c.top), Math.round(r.width)];
      });
    });
    const w = pos[0][2];
    assert.equal(pos[0][1], pos[1][1]); // same row
    assert.equal(pos[0][1], pos[2][1]);
    assert.ok(pos[3][1] > pos[0][1], "4th card on the second row");
    assert.ok(Math.abs(pos[1][0] - w) <= 2 && Math.abs(pos[2][0] - 2 * w) <= 2, JSON.stringify(pos));
  });

  await check("sort button for a static shuffle_container", async () => {
    await page.click("#bs-asc");
    await sleep(600);
    assert.deepEqual(await order("bsgrid"), ["b6", "b5", "b4", "b3", "b2", "b1"]);
  });

  await check("grid in a hidden tab is laid out once shown", async () => {
    await page.click("#show");
    await sleep(800);
    const pos = await page.evaluate(() =>
      ["h1", "h2"].map((id) => Math.round(document.getElementById(id).getBoundingClientRect().left))
    );
    assert.ok(pos[1] - pos[0] >= 100, "cards side by side: " + pos);
  });

  await check("no JavaScript error (container)", async () => {
    assert.deepEqual(errors, []);
  });

  console.log(`${passed} checks passed`);
} catch (e) {
  console.error(e);
  process.exitCode = 1;
} finally {
  await browser.close();
}
