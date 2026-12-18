import type { ExpectStatic } from "vitest";
import type { ClarityType, ClarityValue } from "@stacks/transactions";

// `Matchers` is vitest's extension point: `Assertion` and
// `AsymmetricMatchersContaining` both extend it. The type parameters must match
// vitest's declaration exactly, or TypeScript rejects the merge (TS2428).
// Members are declared inline, so other libraries that add matchers with the
// same names merge with these as overloads instead of conflicting.
declare module "vitest" {
  interface Matchers<R extends void | Promise<void> = void | Promise<void>, T = unknown> {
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
