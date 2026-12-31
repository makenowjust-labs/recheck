/** Returns the commands of a `console` block without their prompts and outputs. */
export const commandsOf = (code: string): string =>
  code
    .split("\n")
    .filter((line) => line.startsWith("$ "))
    .map((line) => line.slice(2))
    .join("\n");
