import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { afterEach, beforeEach, expect, it, vi } from "vitest";

const OPT_OUT_ENV = "CLARINET_DISABLE_VERSION_CHECK";
const sdkVersion: string = JSON.parse(fs.readFileSync("package.json", "utf8")).version;

let projectDir: string;

function write(relativePath: string, content: string) {
  const file = path.join(projectDir, relativePath);
  fs.mkdirSync(path.dirname(file), { recursive: true });
  fs.writeFileSync(file, content);
}

beforeEach(() => {
  projectDir = fs.mkdtempSync(path.join(os.tmpdir(), "clarinet-tool-versions-"));
  write("Clarinet.toml", '[project]\nname = "tool-versions"\n');
  write("settings/Devnet.toml", fs.readFileSync("tests/fixtures/settings/Devnet.toml", "utf8"));
  write(
    "package.json",
    JSON.stringify({
      devDependencies: {
        "@hirosystems/clarinet-sdk": "^3.8.1",
        "@stacks/clarinet-sdk": `^${sdkVersion}`,
        "vitest-environment-clarinet": "^2.6.0",
      },
    }),
  );
  write("node_modules/@stacks/clarinet-sdk/package.json", JSON.stringify({ version: sdkVersion }));
  write("node_modules/vitest-environment-clarinet/package.json", JSON.stringify({ version: "2.6.0" }));
});

afterEach(() => {
  vi.restoreAllMocks();
  delete process.env[OPT_OUT_ENV];
  fs.rmSync(projectDir, { recursive: true, force: true });
});

// Fresh module, so the once flag is reset.
async function freshInitSimnet() {
  vi.resetModules();
  const { initSimnet } = await import("..");
  return initSimnet;
}

function versionWarnings(warn: ReturnType<typeof vi.spyOn>) {
  return warn.mock.calls.map((args) => String(args[0])).filter((m) => m.includes("out of step"));
}

it("warns once per process about out-of-step Clarinet packages", async () => {
  const warn = vi.spyOn(console, "warn").mockImplementation(() => {});
  const initSimnet = await freshInitSimnet();
  const manifestPath = path.join(projectDir, "Clarinet.toml");

  await initSimnet(manifestPath);
  await initSimnet(manifestPath);
  await initSimnet(manifestPath, true);

  const warnings = versionWarnings(warn);
  expect(warnings).toHaveLength(1);
  // Replacement declared: removal only.
  expect(warnings[0]).toContain("\n    npm uninstall @hirosystems/clarinet-sdk\n");
  expect(warnings[0]).toContain("vitest-environment-clarinet 2.6.0 (node_modules)");
  expect(warnings[0]).toContain("npm install --save-dev vitest-environment-clarinet@^4.0.0");
  expect(warnings[0]).toContain(`${OPT_OUT_ENV}=1`);
});

it("stays quiet when the check is turned off", async () => {
  process.env[OPT_OUT_ENV] = "1";
  const warn = vi.spyOn(console, "warn").mockImplementation(() => {});
  const initSimnet = await freshInitSimnet();

  await initSimnet(path.join(projectDir, "Clarinet.toml"));

  expect(versionWarnings(warn)).toHaveLength(0);
});
