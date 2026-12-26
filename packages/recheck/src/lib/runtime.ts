import {
  ConsoleStdout,
  Directory,
  File,
  OpenFile,
  PreopenDirectory,
  WASI,
  wasi,
} from "@bjorn3/browser_wasi_shim";

import type { Inode } from "@bjorn3/browser_wasi_shim";

import type { RuntimeBuffer } from "./runtime-buffer";

/** Request is a message from the runner, which the runtime answers through the buffer. */
export type Request =
  | { type: "load"; url: string }
  | {
      type: "run";
      command: string;
      args: string[];
      url?: string;
      input: string;
      marker: string;
    };

/** WASICommand is a compiled WASI command with the files of its file system by their paths. */
type WASICommand = {
  module: WebAssembly.Module;
  files: Map<string, File>;
};

/** StopError ends a WASI command that the runner told to stop. */
class StopError extends Error {}

/** Output is an output of a WASI command, which is not a terminal unlike `ConsoleStdout`, so messages have no colors. */
class Output extends ConsoleStdout {
  override fd_fdstat_get(): { ret: number; fdstat: wasi.Fdstat | null } {
    const fdstat = new wasi.Fdstat(wasi.FILETYPE_UNKNOWN, 0);
    fdstat.fs_rights_base = BigInt(wasi.RIGHTS_FD_WRITE);
    return { ret: 0, fdstat };
  }

  /** Returns the output that gives each line of the text written to it to the function. */
  static ofLines(write: (line: string) => void): Output {
    const decoder = new TextDecoder();
    let rest = "";
    return new Output((bytes) => {
      const lines = (rest + decoder.decode(bytes, { stream: true })).split(
        "\n",
      );
      rest = lines.pop()!;
      lines.forEach(write);
    });
  }
}

const BROWSERS: [name: string, version: RegExp][] = [
  ["firefox", /Firefox\/([\d.]+)/],
  ["edge", /Edg\/([\d.]+)/],
  ["chrome", /Chrome\/([\d.]+)/],
  ["safari", /Version\/([\d.]+).*Safari\//],
];

/** Returns the name and the version of the browser of the user agent, or the user agent of an unknown browser. */
export const browserNameOf = (userAgent: string): string => {
  for (const [name, version] of BROWSERS) {
    const match = version.exec(userAgent);
    if (match !== null) return `${name} ${match[1]}`;
  }
  return userAgent;
};

/**
 * Returns the files in the bytes of a WebAssembly module by their paths.
 *
 * A file is a custom section named `file:` and its absolute path (e.g. `file:/lib/python315.zip`).
 */
export const readFileSections = (bytes: Uint8Array): Map<string, File> => {
  const files = new Map<string, File>();
  const decoder = new TextDecoder();
  let offset = 8;
  const readSize = (): number => {
    let size = 0;
    for (let shift = 0; ; shift += 7) {
      const byte = bytes[offset++]!;
      size += (byte & 0x7f) * 2 ** shift;
      if ((byte & 0x80) === 0) return size;
    }
  };
  while (offset < bytes.length) {
    const id = bytes[offset++]!;
    const size = readSize();
    const end = offset + size;
    if (id === 0) {
      const nameSize = readSize();
      const name = decoder.decode(bytes.subarray(offset, offset + nameSize));
      if (name.startsWith("file:/")) {
        const data = bytes.slice(offset + nameSize, end);
        files.set(
          name.slice("file:/".length),
          new File(data, { readonly: true }),
        );
      }
    }
    offset = end;
  }
  return files;
};

/** Returns the root directory having the files at their paths. */
const buildRoot = (files: Map<string, File>): Map<string, Inode> => {
  const root = new Map<string, Inode>();
  for (const [path, file] of files) {
    const names = path.split("/");
    let contents = root;
    for (const name of names.slice(0, -1)) {
      let directory = contents.get(name);
      if (!(directory instanceof Directory)) {
        directory = new Directory(new Map());
        contents.set(name, directory);
      }
      contents = (directory as Directory).contents;
    }
    contents.set(names[names.length - 1]!, file);
  }
  return root;
};

/** Returns the message of a plain error, or the error with its name (e.g. `SyntaxError: ...`). */
const describe = (error: unknown): string =>
  error instanceof Error && error.name === "Error"
    ? error.message
    : String(error);

/** Runtime runs the requests of a runner, reporting each run through the buffer shared with it. */
export class Runtime {
  private readonly buffer: RuntimeBuffer;
  private readonly commands: Map<string, Promise<WASICommand>> = new Map();

  constructor(buffer: RuntimeBuffer) {
    this.buffer = buffer;
  }

  /** Answers the request, and marks the run as done. */
  async handle(request: Request): Promise<void> {
    try {
      const [code, err] = await this.dispatch(request);
      this.buffer.finish(code, err);
    } catch (error) {
      this.buffer.finish(1, error instanceof StopError ? "" : describe(error));
    }
  }

  /** Answers the request, and returns the exit code and the standard error of its run. */
  private async dispatch(request: Request): Promise<[number, string]> {
    if (request.type === "load") {
      await this.load(request.url);
      return [0, ""];
    }
    const print = (line: string): void => {
      this.buffer.print(line);
      if (line === request.marker) this.buffer.start();
    };
    if (request.command !== "browser") return this.runWASI(request, print);
    if (request.url !== undefined) {
      throw new Error("The engine of the browser has no command to replace.");
    }
    new Function("print", "runtime", request.input)(
      print,
      browserNameOf(navigator.userAgent),
    );
    return [0, ""];
  }

  /** Loads the WASI command at the URL once, unless the loading fails. */
  private load(url: string): Promise<WASICommand> {
    let command = this.commands.get(url);
    if (command === undefined) {
      command = (async () => {
        const response = await fetch(url);
        if (!response.ok) {
          throw new Error(`${response.status} ${response.statusText}`);
        }
        const bytes = new Uint8Array(await response.arrayBuffer());
        return {
          module: await WebAssembly.compile(bytes),
          files: readFileSections(bytes),
        };
      })().catch((error) => {
        throw new Error(`cannot load ${url}: ${error.message}`);
      });
      this.commands.set(url, command);
      command.catch(() => this.commands.delete(url));
    }
    return command;
  }

  /** Runs the WASI command of the request as a new instance, and returns its exit code and its standard error. */
  private async runWASI(
    request: Request & { type: "run" },
    print: (line: string) => void,
  ): Promise<[number, string]> {
    if (request.url === undefined) {
      throw new Error(`\`${request.command}\` has no URL of a WASI command.`);
    }
    const command = await this.load(request.url);
    const decoder = new TextDecoder();
    let err = "";
    const wasi = new WASI(
      [request.command, ...request.args],
      [],
      [
        new OpenFile(new File(new TextEncoder().encode(request.input))),
        Output.ofLines(print),
        new Output((bytes) => {
          err += decoder.decode(bytes, { stream: true });
        }),
        new PreopenDirectory("/", buildRoot(command.files)),
      ],
      { debug: false },
    );
    // A stopped command ends at its next call of the host, since the worker of a running WebAssembly code does not
    // always end when it is terminated (e.g. on WebKit).
    const imports: { [name: string]: (...args: any[]) => unknown } =
      wasi.wasiImport;
    for (const [name, call] of Object.entries(imports)) {
      imports[name] = (...args) => {
        if (this.buffer.isStopped) throw new StopError();
        return call(...args);
      };
    }
    const instance = await WebAssembly.instantiate(command.module, {
      wasi_snapshot_preview1: imports,
    });
    return [wasi.start(instance as any), err];
  }
}
