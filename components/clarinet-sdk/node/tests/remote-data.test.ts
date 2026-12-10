import fs from "node:fs";
import path from "node:path";
import { Cl } from "@stacks/transactions";
import { describe, expect, it, beforeEach, afterEach, afterAll, beforeAll } from "vitest";

// test the built package and not the source code
// makes it simpler to handle wasm build
import { getProjectContracts, getSDK, initSimnet } from "..";

const api_url = "https://api.testnet.hiro.so";
const counterAddress = "STJCAB2T9TR2EJM7YS4DM2CGBBVTF7BV237Y8KNV.counter";
const sender = "ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG";

const deploymentPlanPath = path.join(
  process.cwd(),
  "tests/fixtures/deployments/default.simnet-plan.yaml",
);
const metadataCachePath = path.join(process.cwd(), "./.cache");

function deleteExistingDeploymentPlan() {
  if (fs.existsSync(deploymentPlanPath)) {
    fs.unlinkSync(deploymentPlanPath);
  }
}

function deleteMetadataFsCache() {
  if (fs.existsSync(metadataCachePath)) {
    fs.rmSync(metadataCachePath, { recursive: true, force: true });
  }
}

beforeEach(() => {
  deleteExistingDeploymentPlan();
});
afterEach(() => {
  deleteExistingDeploymentPlan();
});

beforeAll(() => {
  deleteMetadataFsCache();
});
afterAll(() => {
  deleteMetadataFsCache();
});

// TODO: STJCAB2T9TR2EJM7YS4DM2CGBBVTF7BV237Y8KNV.counter no longer exists on the
// current krypton testnet after the 2026 reset. These tests need to be updated
// to use a new testnet contract once one is available.
describe.skip("simnet remote interactions", { retry: 2 }, async () => {
  const simnet = await getSDK();

  it("can call a remote contract", async () => {
    await simnet.initEmptySession({
      enabled: true,
      api_url,
      initial_height: 56230,
    });
    const { result } = simnet.callReadOnlyFn(counterAddress, "get-count", [], sender);
    expect(result).toStrictEqual(Cl.uint(0));
  });

  it("can call a remote contract at different height", async () => {
    await simnet.initEmptySession({
      enabled: true,
      api_url,
      initial_height: 57000,
    });
    const { result } = simnet.callReadOnlyFn(counterAddress, "get-count", [], sender);
    expect(result).toStrictEqual(Cl.uint(1));
  });

  it("can use at-block", async () => {
    await simnet.initEmptySession({
      enabled: true,
      api_url,
      initial_height: 57000,
    });
    const { result: resultAt56230 } = simnet.callReadOnlyFn(
      counterAddress,
      "get-count-at-block",
      [Cl.uint(56230)],
      sender,
    );
    expect(resultAt56230).toStrictEqual(Cl.ok(Cl.uint(0)));
    const { result: resultAt56300 } = simnet.callReadOnlyFn(
      counterAddress,
      "get-count-at-block",
      [Cl.uint(56300)],
      sender,
    );
    expect(resultAt56300).toStrictEqual(Cl.ok(Cl.uint(1)));
  });

  it("caches metadata", async () => {
    await simnet.initEmptySession({
      enabled: true,
      api_url,
      initial_height: 56230,
    });
    const { result } = simnet.callReadOnlyFn(counterAddress, "get-count", [], sender);
    expect(result).toStrictEqual(Cl.uint(0));

    const cachePath = path.join(process.cwd(), "./.cache/datastore");
    expect(fs.existsSync(cachePath)).toBe(true);
    const files = fs.readdirSync(cachePath);
    expect(files).toHaveLength(10);
    expect(files).toContain(
      "STJCAB2T9TR2EJM7YS4DM2CGBBVTF7BV237Y8KNV_counter_vm-metadata__9__contract_8b1963abdc117b1b925d8f0390bf5001dec17ad91adc5309c00c7d5ac0b5bfd0.json",
    );
  });

  it("can get remote contract source", async () => {
    await simnet.initEmptySession({
      enabled: true,
      api_url,
      initial_height: 56230,
    });
    const source = simnet.getContractSource(counterAddress);
    expect(source).toBeDefined();
    expect(source).toContain("define-data-var");
  });

  it("can get remote contract AST", async () => {
    await simnet.initEmptySession({
      enabled: true,
      api_url,
      initial_height: 56230,
    });
    const ast = simnet.getContractAST(counterAddress);
    expect(ast).toBeDefined();
    expect(ast.expressions).toBeDefined();
    expect(ast.expressions.length).toBeGreaterThan(0);
  });

  it("throws an error if the contract is not available at a given block height", async () => {
    await simnet.initEmptySession({
      enabled: true,
      api_url,
      // the counter contract is deployed at 41613
      initial_height: 41000,
    });
    expect(() => simnet.callReadOnlyFn(counterAddress, "get-count", [], sender)).toThrowError(
      `Call contract function error: ${counterAddress}::get-count() -> Contract '${counterAddress}' does not exist`,
    );
  });

  it("throws an error if the method is not available on an existing contract", async () => {
    await simnet.initEmptySession({
      enabled: true,
      api_url,
      // the counter contract is deployed at 41613
      initial_height: 56231,
    });
    expect(() => simnet.callReadOnlyFn(counterAddress, "doesnt-exist", [], sender)).toThrowError(
      `Call contract function error: ${counterAddress}::doesnt-exist() -> Function 'doesnt-exist' does not exist on contract '${counterAddress}'`,
    );
  });
});

describe("repl settings", { retry: 2 }, async () => {
  it("can use testnet wallet addresses by default", async () => {
    const simnet = await initSimnet("tests/fixtures/ManifestWithMXSDefault.toml", false);
    const accounts = simnet.getAccounts();
    expect([...accounts.values()].every((v) => v.startsWith("ST"))).toBe(true);
    expect(simnet.deployer).toBe("ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM");
  });

  it("can use mainnet wallet addresses", async () => {
    const simnet = await initSimnet("tests/fixtures/ManifestWithMXS.toml", false);
    const accounts = simnet.getAccounts();
    expect([...accounts.values()].every((v) => v.startsWith("SP"))).toBe(true);
    expect(simnet.deployer).toBe("SP1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRCBGD7R");
    const interfaces = simnet.getContractsInterfaces();
    expect([...interfaces.keys()].every((v) => v.startsWith(simnet.deployer))).toBe(true);
  });

  it("can get local and remote contract sources", async () => {
    const simnet = await initSimnet("tests/fixtures/ManifestWithMXS.toml", false);

    const localContractSource = simnet.getContractSource(`${simnet.deployer}.counter`);
    expect(localContractSource).toBeDefined();
    expect(localContractSource).toContain("define-data-var");

    const remoteContractSource = simnet.getContractSource(
      "SP1H1733V5MZ3SZ9XRW9FKYGEZT0JDGEB8Y634C7R.miamicoin-token-v2",
    );
    expect(remoteContractSource).toBeDefined();
    expect(remoteContractSource).toContain("define-data-var");
  });
});

describe("project contracts", { retry: 2 }, () => {
  it("lists only the contracts of the project, with the mainnet wallets on simnet", async () => {
    const contracts = await getProjectContracts("tests/fixtures/ManifestWithMXS.toml");

    expect(contracts.map((c) => [c.name, c.kind])).toStrictEqual([
      ["counter", "project"],
      ["multiplier-trait", "project"],
    ]);
    expect(contracts[0].contractId).toStrictEqual({
      simnet: "SP1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRCBGD7R.counter",
      devnet: "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM.counter",
    });
  });
});
