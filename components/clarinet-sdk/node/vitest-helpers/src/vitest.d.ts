import type { ExpectStatic } from "vitest";
import type { ClarityType, ClarityValue } from "@stacks/transactions";

// `Assertion` and `AsymmetricMatchersContaining` both extend `Matchers`. The
// type parameter names must match vitest's (TS2428). Members sit in the body,
// not an `extends` clause, so same-named matchers from other libraries merge
// as overloads (TS2320).
declare module "vitest" {
  interface Matchers<R, T> {
    toHaveClarityType(expectedType: ClarityType): R;

    toBeOk(expected: ExpectStatic | ClarityValue): R;
    toBeErr(expected: ExpectStatic | ClarityValue): R;

    toBeSome(expected: ExpectStatic | ClarityValue): R;
    toBeNone(): R;

    toBeBool(expected: boolean): R;
    toBeInt(expected: number | bigint): R;
    toBeUint(expected: number | bigint): R;
    toBeAscii(expected: string): R;
    toBeUtf8(expected: string): R;
    toBePrincipal(expected: string): R;
    /** Validate that a BufferCV is equal to the expected Uint8Array or hex string */
    toBeBuff(expected: Uint8Array | string): R;

    toBeList(expected: ExpectStatic[] | ClarityValue[]): R;
    toBeTuple(expected: Record<string, ExpectStatic | ClarityValue>): R;
  }
}
