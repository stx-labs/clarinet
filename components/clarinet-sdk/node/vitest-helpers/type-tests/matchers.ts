import { Cl } from "@stacks/transactions";
import { expect } from "vitest";

expect(Cl.uint(1)).toBeUint(1);
expect(Cl.int(-1)).toBeInt(-1n);
expect(Cl.bool(true)).toBeBool(true);
expect(Cl.ok(Cl.uint(1))).toBeOk(Cl.uint(1));
expect(Cl.none()).toBeNone();
expect(Cl.list([Cl.uint(1)])).toBeList([Cl.uint(1)]);
expect(Cl.tuple({ a: Cl.uint(1) })).toBeTuple({ a: Cl.uint(1) });
expect(Cl.bufferFromHex("00")).toBeBuff("00");

expect({ a: Cl.uint(1) }).toEqual({ a: expect.toBeUint(1) });

// matchers return what vitest's own matchers return
const returned: void = expect(Cl.uint(1)).toBeUint(1);
const resolved: Promise<void> = expect(Promise.resolve(Cl.uint(1))).resolves.toBeUint(1);
void [returned, resolved];

// @ts-expect-error toBeBool takes a boolean
expect(Cl.bool(true)).toBeBool(1);

// @ts-expect-error toBeUint takes a number or a bigint
expect(Cl.uint(1)).toBeUint("1");
