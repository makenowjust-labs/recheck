import { runtimeCommandsOf } from "./runtimes";

describe("runtimeCommandsOf", () => {
  test("returns the URLs of the runtimes of the site", () => {
    const runtimes = {
      ruby: "runtimes/ruby.wasm",
      python: "runtimes/python.wasm",
      "python-regex": "runtimes/python.wasm",
    };
    expect(
      runtimeCommandsOf({ runtimes }, "/recheck/", "https://example.com"),
    ).toEqual({
      ruby: "https://example.com/recheck/runtimes/ruby.wasm",
      python: "https://example.com/recheck/runtimes/python.wasm",
      "python-regex": "https://example.com/recheck/runtimes/python.wasm",
    });
  });

  test("returns nothing for a site without the runtimes", () => {
    expect(runtimeCommandsOf({}, "/", "https://example.com")).toEqual({});
    expect(
      runtimeCommandsOf({ runtimes: {} }, "/", "https://example.com"),
    ).toEqual({});
  });
});
