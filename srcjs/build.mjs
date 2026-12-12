// Build the JavaScript assets of the R package.
// Usage (from srcjs/): npm install && npm run build
import * as esbuild from "esbuild";
import { readFileSync } from "node:fs";

const shufflePkg = JSON.parse(
  readFileSync(new URL("./node_modules/shufflejs/package.json", import.meta.url))
);

const banner = `/*!
 * shufflecards JavaScript bindings - https://github.com/dreamRs/shufflecards
 * Bundles Shuffle.js v${shufflePkg.version} (MIT, Glen Cheney) - https://github.com/glen-cheney/Shuffle
 * Sources: srcjs/ in the package repository. Built with esbuild.
 */`;

const common = {
  bundle: true,
  format: "iife",
  // Shuffle.js v7 targets ES2024: transpile to keep support for older browsers.
  target: ["es2020"],
  minify: false,
  legalComments: "inline",
  banner: { js: banner },
  logLevel: "info",
};

const builds = [
  {
    ...common,
    entryPoints: ["src/index.js"],
    outfile: "../inst/shufflecards/shufflecards.js",
  },
  {
    ...common,
    entryPoints: ["src/widget.js"],
    outfile: "../inst/htmlwidgets/shuffle_widget.js",
    banner: { js: "/* shufflecards htmlwidget binding, built from srcjs/src/widget.js */" },
  },
];

if (process.argv.includes("--watch")) {
  for (const b of builds) {
    const ctx = await esbuild.context(b);
    await ctx.watch();
  }
} else {
  await Promise.all(builds.map((b) => esbuild.build(b)));
}
