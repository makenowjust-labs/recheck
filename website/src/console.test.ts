import { commandsOf } from "./console";

describe("commandsOf", () => {
  test("leaves out the prompt and the output", () => {
    expect(commandsOf("$ recheck '/^a$/'\nInput : /^a$/\nStatus: safe")).toBe(
      "recheck '/^a$/'",
    );
  });

  test("has every command in order", () => {
    expect(commandsOf('$ X="$(foo)"\n$ bar "$X"\n')).toBe(
      'X="$(foo)"\nbar "$X"',
    );
  });
});
