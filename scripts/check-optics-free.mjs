// Guardrail L4's independence made mechanical: everything an application
// compiles — src/, extras/*/Data/, every demo — compiled against every
// installed package but profunctor-lenses, the tests' own dependency.
import { execFileSync } from "node:child_process";
import { mkdtempSync, readdirSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

const packages = readdirSync(".spago", { withFileTypes: true })
  .filter((d) => d.isDirectory() && d.name !== "profunctor-lenses")
  .flatMap((d) => readdirSync(join(".spago", d.name)).map((v) => `.spago/${d.name}/${v}/src/**/*.purs`));

const output = mkdtempSync(join(tmpdir(), "bambik-optics-free-"));
try {
  execFileSync("purs", [
    "compile", "--output", output, ...packages,
    "src/**/*.purs", "extras/*/Data/**/*.purs",
    "demo/7guis/**/*.purs", "demo/nguis/**/*.purs", "demo/diner/**/*.purs", "demo/laws/**/*.purs",
  ], { stdio: ["ignore", "pipe", "pipe"], maxBuffer: 1 << 28 });
  console.log("optics-free: the library, extras and demos compile without profunctor-lenses");
} catch (e) {
  const log = `${e.stdout ?? ""}\n${e.stderr ?? ""}`;
  const errors = log.split("\n").filter((l) => /was not found|^\s*in module/.test(l));
  console.error([...new Set(errors.map((l) => l.trim()))].join("\n") || log);
  process.exitCode = 1;
} finally {
  rmSync(output, { recursive: true, force: true });
}
