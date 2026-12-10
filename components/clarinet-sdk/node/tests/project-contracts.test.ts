import fs from "node:fs";
import http from "node:http";
import type { AddressInfo } from "node:net";
import path from "node:path";
import { getAddressFromPrivateKey } from "@stacks/transactions";
import { afterEach, describe, expect, it, onTestFinished } from "vitest";

// test the built package and not the source code
// makes it simpler to handle wasm build
import { getProjectContracts, initSimnet, type ProjectContract } from "..";

const deployerMnemonic =
  "twice kind fence tip hidden tilt action fragile skin nothing glory cousin green tomorrow spring wrist shed math olympic multiply hip blue scout claw";
const deployerKey = "753b7cc01a1a2e86221266a154af739463fce51219d97e4f856cd7200c3bd2a601";
const deployer = "ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM";
const mainnetDeployer = getAddressFromPrivateKey(deployerKey, "mainnet");

const testnetBoot = "ST000000000000000000002AMW42H";
const mainnetBoot = "SP000000000000000000002Q6VF78";
const sbtcMainnetDeployer = "SM3VDXK3WZZSA84XXFKAFAF15NNZX32CTSG82JFQ4";
const sbtcTestnetDeployer = "SN3VMHXEN64ZZF71JQ5VESXDWTR301XTTXGF4J8F1";

const nftTrait = "SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9.nft-trait";
const testnetNftTrait = "ST1NXBK3K5YYMD6FD41MVNP3JS1GABZ8TRVX023PT.nft-trait";

const deploymentPlanPath = path.join(
  process.cwd(),
  "tests/fixtures/deployments/default.simnet-plan.yaml",
);

// settings/Testnet.toml and settings/Mainnet.toml are not committed, so the
// fixture is copied to a directory where each test writes the ones it needs.
// On Windows the SDK only resolves a manifest path that is relative and uses
// forward slashes, so the copy stays under the package directory.
const copiesDir = "node_modules/.cache";

function copyProject(settings: Record<string, string> = {}) {
  fs.mkdirSync(copiesDir, { recursive: true });
  const projectDir = fs.mkdtempSync(`${copiesDir}/project-contracts-`).replaceAll("\\", "/");
  onTestFinished(() => fs.rmSync(projectDir, { recursive: true, force: true }));
  fs.cpSync("tests/fixtures/project-contracts", projectDir, { recursive: true });
  for (const [network, deployerSettings] of Object.entries(settings)) {
    fs.writeFileSync(
      path.join(projectDir, `settings/${network}.toml`),
      `[network]\nname = "${network.toLowerCase()}"\n\n[accounts.deployer]\n${deployerSettings}\n`,
    );
  }
  return projectDir;
}

const plainMnemonic = `mnemonic = "${deployerMnemonic}"`;
const encryptedMnemonic = `encrypted_mnemonic = "0a1b2c"`;

function find(contracts: ProjectContract[], simnetId: string) {
  const contract = contracts.find((c) => c.contractId.simnet === simnetId);
  if (!contract) throw new Error(`${simnetId} is not listed`);
  return contract;
}

const functionNames = (contractInterface: ProjectContract["interface"]) =>
  contractInterface.functions.map((f) => f.name).sort();

afterEach(() => {
  fs.rmSync(deploymentPlanPath, { force: true });
});

describe("a plain project", () => {
  const manifestPath = "tests/fixtures/Clarinet.toml";

  it("lists its contracts first, then the boot contracts", async () => {
    const contracts = await getProjectContracts(manifestPath);

    const projectContracts = contracts.filter((c) => c.kind === "project");
    expect(projectContracts.map((c) => c.name)).toStrictEqual([
      "block-height-tests",
      "counter",
      "multiplier-contract",
      "multiplier-trait",
      "stacks-trace-test",
    ]);
    expect(contracts.slice(0, projectContracts.length)).toStrictEqual(projectContracts);
    expect(contracts.some((c) => c.kind === "requirement")).toBe(false);
  });

  it("only knows the networks that have a settings file", async () => {
    const contracts = await getProjectContracts(manifestPath);

    const counter = find(contracts, `${deployer}.counter`);
    expect(counter.contractId).toStrictEqual({
      simnet: `${deployer}.counter`,
      devnet: `${deployer}.counter`,
    });
  });

  it("returns the interfaces of the simnet session, private functions included", async () => {
    const contracts = await getProjectContracts(manifestPath);
    const simnet = await initSimnet(manifestPath);
    const sessionInterfaces = simnet.getContractsInterfaces();

    for (const contract of contracts.filter((c) => c.kind === "project")) {
      expect(contract.interface).toStrictEqual(sessionInterfaces.get(contract.contractId.simnet));
      expect(contract.simnetInterface).toBeUndefined();
    }

    const counter = find(contracts, `${deployer}.counter`);
    const innerIncrement = counter.interface.functions.find((f) => f.name === "inner-increment");
    expect(innerIncrement?.access).toBe("private");
  });

  it("lists each boot contract once, with its principal on each network", async () => {
    const contracts = await getProjectContracts(manifestPath);

    const bootNames = contracts.filter((c) => c.kind === "boot").map((c) => c.name);
    expect(new Set(bootNames).size).toBe(bootNames.length);

    const costs = find(contracts, `${testnetBoot}.costs`);
    expect(costs.kind).toBe("boot");
    expect(costs.contractId).toStrictEqual({
      simnet: `${testnetBoot}.costs`,
      devnet: `${testnetBoot}.costs`,
      testnet: `${testnetBoot}.costs`,
      mainnet: `${mainnetBoot}.costs`,
    });
  });

  it("lists another project from an SDK that has a session, leaving it as is", async () => {
    const simnet = await initSimnet(manifestPath);
    const interfacesBefore = simnet.getContractsInterfaces();

    const contracts = await simnet.getProjectContracts(
      process.cwd(),
      "tests/fixtures/project-contracts/Clarinet.toml",
    );

    expect(contracts.filter((c) => c.kind === "project").map((c) => c.name)).toStrictEqual([
      "collectible",
      "registry",
    ]);
    expect(simnet.getContractsInterfaces()).toStrictEqual(interfacesBefore);
  });
});

describe("the sBTC contracts", () => {
  it("are boot contracts with their own id on each network", async () => {
    const contracts = await getProjectContracts("tests/fixtures/ManifestWithSBTC.toml");

    expect(contracts.some((c) => c.kind !== "boot")).toBe(false);
    for (const name of ["sbtc-registry", "sbtc-token", "sbtc-deposit"]) {
      expect(find(contracts, `${sbtcMainnetDeployer}.${name}`).contractId).toStrictEqual({
        simnet: `${sbtcMainnetDeployer}.${name}`,
        devnet: `${deployer}.${name}`,
        testnet: `${sbtcTestnetDeployer}.${name}`,
        mainnet: `${sbtcMainnetDeployer}.${name}`,
      });
    }
  });
});

describe("a project with a requirement", () => {
  it("gives each contract its id on every network", async () => {
    const dir = copyProject({ Testnet: plainMnemonic, Mainnet: plainMnemonic });
    const contracts = await getProjectContracts(`${dir}/Clarinet.toml`);

    const collectible = find(contracts, `${deployer}.collectible`);
    expect(collectible.kind).toBe("project");
    expect(collectible.contractId).toStrictEqual({
      simnet: `${deployer}.collectible`,
      devnet: `${deployer}.collectible`,
      testnet: `${deployer}.collectible`,
      mainnet: `${mainnetDeployer}.collectible`,
    });

    const requirement = find(contracts, nftTrait);
    expect(requirement.kind).toBe("requirement");
    expect(requirement.name).toBe("nft-trait");
    expect(requirement.contractId).toStrictEqual({
      simnet: nftTrait,
      devnet: `${deployer}.nft-trait`,
      testnet: `${deployer}.nft-trait`,
      mainnet: nftTrait,
    });

    const kinds = contracts.map((c) => c.kind);
    expect(kinds.lastIndexOf("project")).toBeLessThan(kinds.indexOf("requirement"));
    expect(kinds.lastIndexOf("requirement")).toBeLessThan(kinds.indexOf("boot"));
  });

  it("leaves out a network whose deployer it can not read", async () => {
    const dir = copyProject({ Testnet: encryptedMnemonic });
    const contracts = await getProjectContracts(`${dir}/Clarinet.toml`);

    expect(find(contracts, `${deployer}.collectible`).contractId).toStrictEqual({
      simnet: `${deployer}.collectible`,
      devnet: `${deployer}.collectible`,
    });
    // used in place on mainnet, whoever deploys the project
    expect(find(contracts, nftTrait).contractId).toStrictEqual({
      simnet: nftTrait,
      devnet: `${deployer}.nft-trait`,
      mainnet: nftTrait,
    });
  });

  it("points a remapped requirement at its destination", async () => {
    const dir = copyProject({ Testnet: plainMnemonic });
    const contracts = await getProjectContracts(`${dir}/ManifestWithRemap.toml`);

    expect(find(contracts, nftTrait).contractId).toStrictEqual({
      simnet: nftTrait,
      devnet: `${deployer}.nft-trait`,
      testnet: testnetNftTrait,
      mainnet: nftTrait,
    });
  });

  it("fetches and caches a missing requirement from the given API", async () => {
    const dir = copyProject();
    const cachedSource = path.join(dir, `cache/requirements/${nftTrait}.clar`);
    const source = fs.readFileSync(cachedSource, "utf8");
    fs.rmSync(path.join(dir, "cache"), { recursive: true });

    const requestedUrls: string[] = [];
    const api = http.createServer((request, response) => {
      requestedUrls.push(request.url ?? "");
      response.setHeader("content-type", "application/json");
      const body =
        request.url === "/v2/pox"
          ? { epochs: [{ epoch_id: "Epoch20", start_height: 0 }] }
          : { source_code: source, bitcoin_block: { height: 1 }, clarity_version: null };
      response.end(JSON.stringify(body));
    });
    await new Promise<void>((resolve) => api.listen(0, "127.0.0.1", resolve));
    onTestFinished(() => void api.close());
    const { port } = api.address() as AddressInfo;

    const contracts = await getProjectContracts(`${dir}/Clarinet.toml`, {
      apiUrl: `http://127.0.0.1:${port}`,
    });

    expect(requestedUrls).toStrictEqual([
      `/extended/v3/smart-contracts/${nftTrait}?include=source_code`,
      "/v2/pox",
    ]);
    expect(functionNames(find(contracts, nftTrait).interface)).toStrictEqual([]);
    expect(fs.readFileSync(cachedSource, "utf8")).toBe(source);
  });

  it("writes nothing to a project whose requirements are cached", async () => {
    const dir = copyProject();
    const listFiles = () => fs.readdirSync(dir, { recursive: true }).sort();
    const filesBefore = listFiles();

    await getProjectContracts(`${dir}/Clarinet.toml`);

    expect(listFiles()).toStrictEqual(filesBefore);
  });
});

describe("a contract with #[env(simnet)] code", () => {
  it("has an on-chain interface and a simnet one", async () => {
    const dir = copyProject();
    const contracts = await getProjectContracts(`${dir}/Clarinet.toml`);

    const collectible = find(contracts, `${deployer}.collectible`);
    const onChainFunctions = [
      "get-last-token-id",
      "get-owner",
      "get-token-uri",
      "mint",
      "mint-next",
      "transfer",
    ];
    expect(functionNames(collectible.interface)).toStrictEqual(onChainFunctions);
    expect(collectible.simnetInterface).toBeDefined();
    expect(functionNames(collectible.simnetInterface!)).toStrictEqual(
      [...onChainFunctions, "mint-for"].sort(),
    );
  });

  it("leaves simnetInterface out of the contracts it does not change", async () => {
    const dir = copyProject();
    const contracts = await getProjectContracts(`${dir}/Clarinet.toml`);

    const registry = find(contracts, `${deployer}.registry`);
    expect(functionNames(registry.interface)).toStrictEqual(["get-name", "set-name"]);
    expect("simnetInterface" in registry).toBe(false);
    expect("simnetInterface" in find(contracts, nftTrait)).toBe(false);
  });
});
