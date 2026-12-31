import prismIncludeLanguages from "@theme-original/prism-include-languages";

// The docs write the escape character as `␛`, which is visible in the source.
const colored = (code) => ({
  pattern: new RegExp(`␛\\[${code}m.*?␛\\[0m`),
  inside: { "ansi-escape": /␛\[\d+m/ },
});

export default function prismIncludeLanguagesWithConsole(PrismObject) {
  prismIncludeLanguages(PrismObject);
  const shellSession = PrismObject.languages["shell-session"];
  PrismObject.languages.console = {
    ...shellSession,
    output: {
      pattern: shellSession.output,
      inside: {
        "ansi-red": colored(41),
        "ansi-green": colored(42),
        "ansi-blue": colored(44),
      },
    },
  };
}
