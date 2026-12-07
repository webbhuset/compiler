// Checks that a call to a kernel function, or to a top-level alias of a
// function or constructor, is emitted without A2..A9 when it has all its
// arguments, and that the program still computes the same values. Builds
// the project next to this script in dev and --optimize mode.
//
// Usage: node tests/direct-calls/run.mjs <path to elm binary>

import { spawnSync } from "node:child_process";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { fileURLToPath } from "node:url";

// A setup problem, not a test failure: exits with 2 so it isn't mistaken for
// a wrong call form.
const setupFailure = (message) => {
  console.log(message);
  process.exit(2);
};

const here = path.dirname(fileURLToPath(import.meta.url));

// `make` links the built compiler as `whelm` in the repo root.
const elm = path.resolve(process.argv[2] ?? "whelm");

// What the program sends through its `report` port.
const expected = ["2", "3", "True", "3", "123", "456", "3", "12", "same tag", "13", "html built", "1,2,0"];

// In the output: the call forms this test is about.
const present = [
  "_Basics_modBy.f(",
  "_String_startsWith.f(",
  "_Json_decodeField.f(",
  "_String_foldl.f(",
  // attributes first, then children, for Html.div and its alias myDiv
  "$elm$html$Html$div.f(_List_Nil,_List_fromArray([$elm$html$Html$text($elm$core$String$fromInt(n))]))",
  // wrappers marked pure, so a minifier can drop the ones nothing uses
  "$author$project$Main$add3 = /* @__PURE__ */ F3($author$project$Main$fn$add3);",
  "$author$project$Main$Rect = /* @__PURE__ */ F2(",
  "$author$project$Main$fn$add3(4, 5, 6)",
  "$author$project$Main$adder(1)(2)",
];

// Not in the output: the same calls through A2..A9.
const absent = [
  /A[2-9]\(\$author\$project\$Main\$/,
  /A2\(\$elm\$core\$Basics\$modBy,/,
  /A2\(\$elm\$core\$String\$startsWith,/,
  /A2\(\$elm\$json\$Json\$Decode\$field,/,
  /A[34]\(\$elm\$core\$String\$foldl,/,
  /A2\(\$elm\$html\$Html\$div,/,
  /\$author\$project\$Main\$myDiv\.f\(/,
];

// The compiled file, or undefined after recording the failed build as a
// failed check: the compiler failing on this program is a test failure.
const compile = async (dir, extraArgs, output) => {
  const r = spawnSync(elm, ["make", "src/Main.elm", "--output=" + output, ...extraArgs], {
    cwd: dir,
    encoding: "utf8",
  });
  if (r.error) {
    setupFailure(`could not run ${elm}: ${r.error.message}`);
  }
  let built;
  await check(`elm make ${extraArgs.join(" ")} succeeds`, () => {
    if (r.status !== 0) throw new Error(`${r.stdout}${r.stderr}`);
    built = path.join(dir, output);
  });
  return built;
};

// Runs a compiled script and resolves to the first list it sends on `report`.
const reported = (file) =>
  new Promise((resolve, reject) => {
    const timer = setTimeout(() => reject(new Error("nothing sent on report within 5 s")), 5000);
    const scope = {};
    new Function(fs.readFileSync(file, "utf8")).call(scope);
    const app = scope.Elm.Main.init();
    app.ports.report.subscribe((values) => {
      clearTimeout(timer);
      resolve(values);
    });
  });

if (!fs.existsSync(elm)) {
  setupFailure(`no elm binary at ${elm}: run \`make\` in the repo root, or pass the binary as the first argument`);
}

const dir = fs.mkdtempSync(path.join(os.tmpdir(), "direct-calls-"));
fs.copyFileSync(path.join(here, "elm.json"), path.join(dir, "elm.json"));
fs.cpSync(path.join(here, "src"), path.join(dir, "src"), { recursive: true });

const results = [];
const check = async (name, fn) => {
  try {
    await fn();
    results.push({ name, ok: true });
  } catch (e) {
    results.push({ name, ok: false, why: e instanceof Error ? e.message : String(e) });
  }
};

for (const [mode, flags] of [["dev", []], ["--optimize", ["--optimize"]]]) {
  const file = await compile(dir, flags, `main-${mode.replace(/^--/, "")}.js`);
  if (!file) continue;

  await check(`${mode}: computes the expected values`, async () => {
    const got = JSON.stringify(await reported(file));
    if (got !== JSON.stringify(expected)) {
      throw new Error(`computed ${got}, expected ${JSON.stringify(expected)}`);
    }
  });

  // A call can be split over several lines (`A2(\n\t\t$f,`), so the checks
  // read the output with line breaks and indentation after `(` removed.
  const flat = fs.readFileSync(file, "utf8").replace(/[\n\t]/g, "").replace(/\( +/g, "(");

  for (const pattern of present) {
    await check(`${mode}: has ${pattern}`, () => {
      if (!flat.includes(pattern)) throw new Error("missing");
    });
  }
  for (const pattern of absent) {
    await check(`${mode}: no ${pattern.source}`, () => {
      const found = flat.match(new RegExp(pattern.source + "[^)]{0,60}"));
      if (found) throw new Error(`found ${found[0]}`);
    });
  }
}

// The source map names each function by reading its definition's text, so an
// annotated wrapper must still be recognised: the constructor Rect has two
// fields, so its definition is `var … = /* @__PURE__ */ F2(`.
const mapped = await compile(dir, ["--optimize", "--sourcemap"], "main-map.js");
if (mapped) {
  const names = JSON.parse(fs.readFileSync(mapped + ".map", "utf8")).names;
  for (const name of ["Main.Rect", "Main.add3"]) {
    await check(`source map names ${name}`, () => {
      if (!names.includes(name)) throw new Error(`not among ${names.length} names`);
    });
  }
}

for (const r of results) {
  console.log(`${r.ok ? "PASS" : "FAIL"}  ${r.name}${r.ok ? "" : "\n      " + r.why}`);
}
const ok = results.every((r) => r.ok);
if (ok) {
  fs.rmSync(dir, { recursive: true });
} else {
  console.log(`(project kept in ${dir})`);
}
process.exit(ok ? 0 : 1);
