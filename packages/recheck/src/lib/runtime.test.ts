import { createServer } from "node:http";

import type { AddressInfo } from "node:net";

import { Runtime, browserNameOf, readFileSections } from "./runtime";
import { RuntimeBuffer } from "./runtime-buffer";

const text = (value: string): number[] => [...new TextEncoder().encode(value)];

/** The bytes with their size before them, in two bytes of LEB128. */
const sized = (...content: number[]): number[] => [
  (content.length & 0x7f) | 0x80,
  content.length >> 7,
  ...content,
];

const section = (id: number, ...content: number[]): number[] => [
  id,
  ...sized(...content),
];

const name = (value: string): number[] => [value.length, ...text(value)];

const I32 = 0x7f;
const I64 = 0x7e;

const IMPORTS: [name: string, params: number[], results: number[]][] = [
  ["fd_write", [I32, I32, I32, I32], [I32]],
  ["proc_exit", [I32], []],
  ["fd_read", [I32, I32, I32, I32], [I32]],
  ["fd_fdstat_get", [I32, I32], [I32]],
  ["path_open", [I32, I32, I32, I32, I32, I64, I64, I32, I32], [I32]],
];

/** The bytes of a WASI command importing `IMPORTS`, which runs the code with the data at the start of its memory. */
const wasiCommand = (code: number[], data: number[]): Uint8Array =>
  new Uint8Array([
    ...[0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00],
    ...section(
      1,
      IMPORTS.length + 1,
      ...IMPORTS.flatMap(([, params, results]) => [
        ...[0x60, params.length, ...params],
        ...[results.length, ...results],
      ]),
      ...[0x60, 0, 0],
    ),
    ...section(
      2,
      IMPORTS.length,
      ...IMPORTS.flatMap(([field], index) => [
        ...name("wasi_snapshot_preview1"),
        ...[...name(field), 0x00, index],
      ]),
    ),
    ...section(3, 1, IMPORTS.length),
    ...section(5, 1, 0x00, 1),
    ...section(
      7,
      2,
      ...[...name("memory"), 0x02, 0],
      ...[...name("_start"), 0x00, IMPORTS.length],
    ),
    ...section(10, 1, ...sized(0, ...code, 0x0b)),
    ...section(11, 1, ...[0x00, 0x41, 0, 0x0b], ...sized(...data)),
  ]);

/**
 * The bytes of a WASI command that prints the line to the file descriptor and exits with the code:
 *
 * ```wat
 * (drop (call $fd_write (i32.const <fd>) (i32.const 0) (i32.const 1) (i32.const 64)))
 * (call $proc_exit (i32.const <code>))
 * ```
 */
const command = (line: string, code: number, fd: number = 1): Uint8Array => {
  const output = text(`${line}\n`);
  return wasiCommand(
    [
      ...[0x41, fd, 0x41, 0, 0x41, 1, 0x41, 0xc0, 0x00, 0x10, 0, 0x1a],
      ...[0x41, code, 0x10, 1],
    ],
    [8, 0, 0, 0, output.length, 0, 0, 0, ...output],
  );
};

/**
 * The bytes of a WASI command that prints the file at the path and exits with the file type of the standard output:
 *
 * ```wat
 * (drop (call $path_open (i32.const 3) (i32.const 0) (i32.const 16) (i32.const <length>)
 *   (i32.const 0) (i64.const 0) (i64.const 0) (i32.const 0) (i32.const 8)))
 * (drop (call $fd_read (i32.load (i32.const 8)) (i32.const 0) (i32.const 1) (i32.const 4)))
 * (drop (call $fd_write (i32.const 1) (i32.const 0) (i32.const 1) (i32.const 12)))
 * (drop (call $fd_fdstat_get (i32.const 1) (i32.const 0)))
 * (call $proc_exit (i32.load8_u (i32.const 0)))
 * ```
 *
 * The number of the bytes that `fd_read` reads becomes the length that `fd_write` writes.
 */
const cat = (path: string): Uint8Array =>
  wasiCommand(
    [
      ...[0x41, 3, 0x41, 0, 0x41, 16, 0x41, path.length],
      ...[0x41, 0, 0x42, 0, 0x42, 0, 0x41, 0, 0x41, 8, 0x10, 4, 0x1a],
      ...[0x41, 8, 0x28, 2, 0, 0x41, 0, 0x41, 1, 0x41, 4, 0x10, 2, 0x1a],
      ...[0x41, 1, 0x41, 0, 0x41, 1, 0x41, 12, 0x10, 0, 0x1a],
      ...[0x41, 1, 0x41, 0, 0x10, 3, 0x1a],
      ...[0x41, 0, 0x2d, 0, 0, 0x10, 1],
    ],
    [...[0, 1, 0, 0, 64, 0, 0, 0], ...new Array(8).fill(0), ...text(path)],
  );

const custom = (title: string, ...content: number[]): number[] =>
  section(0, ...name(title), ...content);

const urlOf = (bytes: Uint8Array): string =>
  `data:application/wasm;base64,${Buffer.from(bytes).toString("base64")}`;

const run = async (
  request: { command: string; url?: string; input?: string },
  buffer: RuntimeBuffer = new RuntimeBuffer(),
): Promise<{ code: number; out: string; err: string }> => {
  await new Runtime(buffer).handle({
    type: "run",
    args: ["-"],
    input: "",
    marker: "start",
    ...request,
  });
  expect(buffer.waitDone(0)).toBe(true);
  return { code: buffer.code, out: buffer.output, err: buffer.error };
};

test("browserNameOf", () => {
  expect(
    browserNameOf(
      "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/142.0.0.0 Safari/537.36",
    ),
  ).toBe("chrome 142.0.0.0");
  expect(
    browserNameOf(
      "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/142.0.0.0 Safari/537.36 Edg/142.0.0.0",
    ),
  ).toBe("edge 142.0.0.0");
  expect(
    browserNameOf(
      "Mozilla/5.0 (Macintosh; Intel Mac OS X 10.15; rv:160.0) Gecko/20100101 Firefox/160.0",
    ),
  ).toBe("firefox 160.0");
  expect(
    browserNameOf(
      "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/605.1.15 (KHTML, like Gecko) Version/27.2 Safari/605.1.15",
    ),
  ).toBe("safari 27.2");
  expect(browserNameOf("Node.js/26")).toBe("Node.js/26");
});

test("readFileSections", () => {
  const bytes = new Uint8Array([
    ...command("x", 0),
    ...custom("file:/lib/a.zip", 1, 2, 3),
    ...custom("name", 4),
    ...custom("file:/b", ...new Array(100).fill(5)),
  ]);
  const files = readFileSections(bytes);
  expect([...files.keys()]).toEqual(["lib/a.zip", "b"]);
  expect([...files.get("lib/a.zip")!.data]).toEqual([1, 2, 3]);
  expect(files.get("b")!.data.length).toBe(100);
});

test("Runtime: the browser", async () => {
  const input = "print('runtime ' + runtime); print('start'); print('time 1');";
  const buffer = new RuntimeBuffer();
  expect(await run({ command: "browser", input }, buffer)).toEqual({
    code: 0,
    out: `runtime ${navigator.userAgent}\nstart\ntime 1\n`,
    err: "",
  });
  expect(buffer.waitStart(0)).toBe(true);

  expect(await run({ command: "browser", input: "new RegExp('(')" })).toEqual({
    code: 1,
    out: "",
    err: "SyntaxError: Invalid regular expression: /(/: Unterminated group",
  });
  expect(await run({ command: "browser", url: "node.wasm" })).toEqual({
    code: 1,
    out: "",
    err: "The engine of the browser has no command to replace.",
  });
});

test("Runtime: a WASI command", async () => {
  expect(
    await run({ command: "ruby", url: urlOf(command("start", 0)) }),
  ).toEqual({ code: 0, out: "start\n", err: "" });
  expect(await run({ command: "ruby", url: urlOf(command("x", 3)) })).toEqual({
    code: 3,
    out: "x\n",
    err: "",
  });
  expect(
    await run({ command: "ruby", url: urlOf(command("error", 1, 2)) }),
  ).toEqual({ code: 1, out: "", err: "error\n" });
  expect(await run({ command: "ruby" })).toEqual({
    code: 1,
    out: "",
    err: "`ruby` has no URL of a WASI command.",
  });
  const broken = urlOf(new Uint8Array([1, 2, 3]));
  const failure = await run({ command: "ruby", url: broken });
  expect(failure.code).toBe(1);
  expect(failure.err).toMatch(/^cannot load data:application\/wasm;/);
});

test("Runtime: a WASI command with files", async () => {
  for (const [path, out] of [
    ["lib/a.txt", "foo\n"],
    ["lib/b.txt", "bar\n"],
  ] as const) {
    const bytes = new Uint8Array([
      ...cat(path),
      ...custom("file:/lib/a.txt", ...text("foo\n")),
      ...custom("file:/lib/b.txt", ...text("bar\n")),
    ]);
    // The type of the standard output is not a terminal but unknown, which is 0.
    expect(await run({ command: "ruby", url: urlOf(bytes) })).toEqual({
      code: 0,
      out,
      err: "",
    });
  }
});

test("Runtime: a WASI command that the server does not have", async () => {
  const server = createServer((_, response) => response.writeHead(404).end());
  await new Promise<void>((resolve) => server.listen(0, "127.0.0.1", resolve));
  const url = `http://127.0.0.1:${(server.address() as AddressInfo).port}/ruby.wasm`;
  try {
    expect(await run({ command: "ruby", url })).toEqual({
      code: 1,
      out: "",
      err: `cannot load ${url}: 404 Not Found`,
    });
  } finally {
    server.closeAllConnections();
    server.close();
  }
});

test("Runtime: a stopped WASI command", async () => {
  const buffer = new RuntimeBuffer();
  buffer.stop();
  expect(
    await run({ command: "ruby", url: urlOf(command("start", 0)) }, buffer),
  ).toEqual({ code: 1, out: "", err: "" });
});

test("Runtime: load", async () => {
  const buffer = new RuntimeBuffer();
  const runtime = new Runtime(buffer);
  await runtime.handle({ type: "load", url: urlOf(command("x", 0)) });
  expect(buffer.waitDone(0)).toBe(true);
  expect(buffer.code).toBe(0);

  buffer.reset();
  await runtime.handle({ type: "load", url: urlOf(new Uint8Array([1])) });
  expect(buffer.waitDone(0)).toBe(true);
  expect(buffer.code).toBe(1);
  expect(buffer.error).toMatch(/^cannot load data:application\/wasm;/);
});
