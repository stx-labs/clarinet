import { Cl } from "@stacks/transactions";
import { expect } from "vitest";

// matchers return what vitest's own matchers return
const returned: void = expect(Cl.uint(1)).toBeUint(1);
const resolved: Promise<void> = expect(Promise.resolve(Cl.uint(1))).resolves.toBeUint(1);
void [returned, resolved];

// @ts-expect-error toBeBool takes a boolean
expect(Cl.bool(true)).toBeBool(1);

// @ts-expect-error toBeUint takes a number or a bigint
expect(Cl.uint(1)).toBeUint("1");
