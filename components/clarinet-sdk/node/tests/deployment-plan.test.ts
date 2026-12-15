import fs from "node:fs";
import path from "node:path";
import { describe, expect, it, beforeEach, afterEach } from "vitest";

// test the built package and not the source code
// makes it simpler to handle wasm build
import { initSimnet, generateDeployement } from "..";
import { Cl } from "@stacks/transactions";

// Boot contracts with valid interfaces deployed through Epoch24 (LightManifest.toml highest epoch):
// 9 names × 2 addresses (genesis has no functions) = 18
const bootContractsEpoch24 = 18;
// Boot contracts with valid interfaces deployed through Epoch31 (Clarinet.toml highest epoch):
// epoch24 base + 3 more names × 2 addresses + 3 sbtc contracts = +9
const bootContractsEpoch31 = bootContractsEpoch24 + 9;

const deploymentPlanPath = path.join(
  process.cwd(),
  "tests/fixtures/deployments/default.simnet-plan.yaml",
);

const customDeploymentPlanPath = path.join(
  process.cwd(),
  "tests/fixtures/deployments/custom.simnet-plan.yaml",
);

const onDiskDeploymentPlanPath = path.join(
  process.cwd(),
  "tests/fixtures/deployments/on-disk.simnet-plan.yaml",
);

function deleteExistingDeploymentPlan() {
  if (fs.existsSync(deploymentPlanPath)) {
    fs.unlinkSync(deploymentPlanPath);
  }
}

beforeEach(() => {
  deleteExistingDeploymentPlan();
});

afterEach(() => {
  deleteExistingDeploymentPlan();
});

describe("generate deployment plans test", async () => {
  it("generates deployment plan without starting a session", async () => {
    expect(fs.existsSync(deploymentPlanPath)).toBe(false);
    const success = await generateDeployement("tests/fixtures/Clarinet.toml");
    expect(success).toBe(true);
    expect(fs.existsSync(deploymentPlanPath)).toBe(true);
  })
});

// on Windows, these paths use `\` separators
describe.each([
  ["absolute", path.resolve("tests/fixtures/Clarinet.toml")],
  ["platform-separated", path.join("tests", "fixtures", "Clarinet.toml")],
])("with a %s manifest path", (_, manifestPath) => {
  it("generates the deployment plan in the project", async () => {
    expect(await generateDeployement(manifestPath)).toBe(true);
    expect(fs.existsSync(deploymentPlanPath)).toBe(true);
  });

  it("starts a session with the project contracts", async () => {
    const simnet = await initSimnet(manifestPath, true);

    expect(fs.existsSync(deploymentPlanPath)).toBe(true);
    const contracts = simnet.getContractsInterfaces();
    expect(contracts.get(`${simnet.deployer}.counter`)).toBeDefined();
  });
});

describe("initSimnet deployment plans test", async () => {
  it("simnet deployment plan is created if it does not exist", async () => {
    expect(fs.existsSync(deploymentPlanPath)).toBe(false);

    // load a new simnet with no cache
    const simnet = await initSimnet("tests/fixtures/Clarinet.toml", true);

    expect(fs.existsSync(deploymentPlanPath)).toBe(true);

    // make sure the simnet is running
    expect(simnet.blockHeight).toBe(3);
  });

  it("can use custom deployment plan", async () => {
    fs.copyFileSync(customDeploymentPlanPath, deploymentPlanPath);
    expect(fs.existsSync(deploymentPlanPath)).toBe(true);
    const simnet = await initSimnet("tests/fixtures/Clarinet.toml", true);

    // test that all 3 contracts are deployed
    const contracts = simnet.getContractsInterfaces();
    expect(contracts.size).toBe(bootContractsEpoch31 + 5);

    // the additional custom tx should have been applied
    const count = simnet.getDataVar("counter", "count");
    expect(count).toStrictEqual(Cl.uint(2));
  });

  it("re-applies contract call tx when the deployment plan is updated", async () => {
    fs.copyFileSync(customDeploymentPlanPath, deploymentPlanPath);
    expect(fs.existsSync(deploymentPlanPath)).toBe(true);
    const simnet = await initSimnet("tests/fixtures/LightManifest.toml", true);

    // only two contract should be deployed with the light manifest
    const contracts = simnet.getContractsInterfaces();
    expect(contracts.size).toBe(bootContractsEpoch24 + 2);

    // the additional custom tx should have been applied
    const count = simnet.getDataVar("counter", "count");
    expect(count).toStrictEqual(Cl.uint(2));
  });

  it("can handle contract removal", async () => {
    // generate the simnet deployment plan
    await initSimnet("tests/fixtures/Clarinet.toml", true);

    // rename the counter.clar to _counter.clar
    fs.renameSync(
      "tests/fixtures/contracts/counter.clar",
      "tests/fixtures/contracts/_counter.clar",
    );
    const manifestContent = fs.readFileSync("tests/fixtures/Clarinet.toml", "utf-8");
    const newContent = manifestContent.replace("counter.clar", "_counter.clar");
    fs.writeFileSync("tests/fixtures/Clarinet.toml", newContent);

    const simnet = await initSimnet("tests/fixtures/Clarinet.toml", true);
    const contractInterfaces = simnet.getContractsInterfaces();
    expect(contractInterfaces.get(`${simnet.deployer}.counter`)).toBeDefined();

    // revert the changes
    fs.renameSync(
      "tests/fixtures/contracts/_counter.clar",
      "tests/fixtures/contracts/counter.clar",
    );
    fs.writeFileSync("tests/fixtures/Clarinet.toml", manifestContent);
  });
});

describe("initSimnet with useOnDiskDeploymentPlan", () => {
  const options = { trackCosts: false, trackCoverage: false, useOnDiskDeploymentPlan: true };

  it("runs the plan as it is and leaves the file untouched", async () => {
    fs.copyFileSync(onDiskDeploymentPlanPath, deploymentPlanPath);
    const plan = fs.readFileSync(deploymentPlanPath, "utf-8");

    const simnet = await initSimnet("tests/fixtures/LightManifest.toml", true, options);

    // the genesis wallets of the plan, not the ones of settings/Devnet.toml
    const extra = "SP2DP6AHTRJD4JGPYYRDGWCACN4D3EV6SHWA94XCQ";
    expect(simnet.getAccounts().get("extra")).toBe(extra);
    expect(simnet.getAssetsMap().get("STX")?.get(extra)).toBe(1000000n);
    expect(simnet.getAccounts().has("wallet_2")).toBe(false);
    // the batches and epochs of the plan
    expect(simnet.getDataVar("counter", "count")).toStrictEqual(Cl.uint(2));
    expect(simnet.currentEpoch).toBe("3.0");

    expect(fs.readFileSync(deploymentPlanPath, "utf-8")).toBe(plan);
  });

  it("fails without a plan on disk", async () => {
    await expect(
      initSimnet("tests/fixtures/LightManifest.toml", true, options),
    ).rejects.toMatch("deployments/default.simnet-plan.yaml not found");
    expect(fs.existsSync(deploymentPlanPath)).toBe(false);
  });

  it("fails when the plan does not publish a contract of the manifest", async () => {
    fs.copyFileSync(onDiskDeploymentPlanPath, deploymentPlanPath);
    const plan = fs.readFileSync(deploymentPlanPath, "utf-8");

    await expect(initSimnet("tests/fixtures/Clarinet.toml", true, options)).rejects.toMatch(
      "does not publish the contract `block-height-tests` of the manifest",
    );
    expect(fs.readFileSync(deploymentPlanPath, "utf-8")).toBe(plan);
  });
});
