import {
  DIALECT_TITLES,
  USAGE_LABELS,
  byCategory,
  dialectOf,
  dialectsOf,
  extract,
  formValues,
  isPromoted,
  params,
  paramsOf,
  parseParams,
  selectValues,
  titleOf,
} from "./params";

import type { Build } from "./builds";
import type { Mode } from "./params";

const dev: Build = { type: "dev" };

describe("parseParams", () => {
  test("falls back to the default values", () => {
    const parsed = parseParams({}, dev);
    expect(parsed.checker).toBe("auto");
    expect(parsed.logger).toBe("off");
    expect(parsed.timeout).toBe(10000);
    expect(parsed.runtimeAttack).toBe(false);
    expect(parsed.runtimeAttackTimeout).toBe(1000);
    expect(parsed.dialect).toEqual({ name: "javascript", usage: "auto" });
    expect(Object.keys(parsed).sort()).toEqual(
      paramsOf(dev)
        .filter(({ setting }) => setting === null)
        .map(({ name }) => name)
        .sort(),
    );
  });

  test("parses the form values by type", () => {
    const parsed = parseParams(
      {
        checker: "fuzz",
        logger: "on",
        timeout: "3000",
        maxDegree: "2",
        runtimeAttack: "true",
      },
      dev,
    );
    expect(parsed.runtimeAttack).toBe(true);
    expect(parsed.checker).toBe("fuzz");
    expect(parsed.logger).toBe("on");
    expect(parsed.timeout).toBe(3000);
    expect(parsed.maxDegree).toBe(2);
  });

  test("parses the settings of the dialect into the dialect", () => {
    expect(parseParams({ dialectUtf8: "false" }, dev).dialect).toEqual({
      name: "javascript",
      usage: "auto",
    });
    expect(parseParams({ dialectUsage: "match-loop" }, dev).dialect).toEqual({
      name: "javascript",
      usage: "match-loop",
    });
    expect(
      parseParams(
        { dialect: "perl", dialectUtf8: "false", dialectSource: "string" },
        dev,
      ).dialect,
    ).toEqual({ name: "perl", utf8: false, source: "string", usage: "auto" });
    expect(parseParams({ dialect: "perl" }, dev).dialect).toEqual({
      name: "perl",
      utf8: true,
      source: "literal",
      usage: "auto",
    });
    expect(
      parseParams({ dialect: "python", dialectType: "bytes" }, dev).dialect,
    ).toEqual({ name: "python", usage: "auto", type: "bytes" });
    expect(
      parseParams({ dialect: "ruby", dialectEncoding: "ASCII-8BIT" }, dev)
        .dialect,
    ).toEqual({ name: "ruby", usage: "auto", encoding: "ASCII-8BIT" });
    expect(
      parseParams({ dialect: "java", dialectUsage: "full-match" }, dev).dialect,
    ).toEqual({ name: "java", usage: "full-match" });
    expect(
      parseParams({ dialect: "boost-regex", dialectUsage: "prefix-match" }, dev)
        .dialect,
    ).toEqual({ name: "boost-regex", usage: "prefix-match", type: "char" });
    // A value of another dialect's setting is not taken.
    expect(
      parseParams({ dialect: "ruby", dialectEncoding: "str" }, dev).dialect,
    ).toEqual({ name: "ruby", usage: "auto", encoding: "UTF-8" });
    expect(
      parseParams({ dialect: "ruby", dialectUsage: "full-match" }, dev).dialect,
    ).toEqual({ name: "ruby", usage: "auto", encoding: "UTF-8" });
    expect(parseParams({ dialect: "python" }, dev)).not.toHaveProperty(
      "dialectType",
    );
  });

  test("ignores unknown values", () => {
    expect(parseParams({ input: "/a/", unknown: 1 }, dev)).not.toHaveProperty(
      "input",
    );
  });
});

describe("paramsOf", () => {
  test("follows the schema with the Playground options", () => {
    expect(params.slice(0, 4).map(({ name }) => name)).toEqual([
      "checker",
      "logger",
      "timeout",
      "dialect",
    ]);
    const names = params.map(({ name }) => name);
    expect(names.slice(4, 9)).toEqual([
      "dialectUsage",
      "dialectType",
      "dialectEncoding",
      "dialectUtf8",
      "dialectSource",
    ]);
    expect(params.find(({ name }) => name === "attackTimeout")?.type).toBe(
      "duration",
    );
  });

  test("hides the parameters newer than the release", () => {
    const old: Build = { type: "release", version: "4.6.2" };
    const names = paramsOf(old).map(({ name }) => name);
    expect(names).toContain("checker");
    expect(names).not.toContain("dialect");
    expect(parseParams({ dialect: "python" }, old)).not.toHaveProperty(
      "dialect",
    );
    const perl = params.filter(
      ({ name, dialects }) =>
        !["repairAttackTimeout", "repairTimeout"].includes(name) &&
        (dialects === null || dialects.includes("perl")),
    );
    expect(paramsOf({ type: "release", version: "5.0.0" }, "perl")).toEqual(
      perl.filter(
        ({ name }) =>
          !["maxBoostRounds", "maxExtensionVMIteration"].includes(name),
      ),
    );
    expect(paramsOf({ type: "release", version: "5.1.0" }, "perl")).toEqual(
      perl,
    );
    expect(paramsOf(dev, "perl")).toEqual(perl);
  });

  test("hides the parameters without an effect in the mode", () => {
    const names = (mode: Mode) =>
      paramsOf(dev, "javascript", mode).map(({ name }) => name);
    const check = names("check");
    const repair = names("repair");
    expect(repair.filter((name) => !check.includes(name))).toEqual([
      "repairAttackTimeout",
      "repairTimeout",
    ]);
    expect(check.filter((name) => !repair.includes(name))).toEqual([
      "timeout",
      "attackStringCharacteristics",
      "maxRefutedAttackPartSize",
      "maxRefutedAttacks",
      "maxRuntimeAttackStringSize",
      "runtimeAttack",
      "runtimeAttackCompileTimeout",
      "runtimeAttackLimit",
      "runtimeAttackTimeout",
    ]);
    const parsed = parseParams({ repairTimeout: "500" }, dev, "repair");
    expect(parsed.repairTimeout).toBe(500);
    expect(parsed).not.toHaveProperty("timeout");
  });

  test("hides the dialects newer than the release", () => {
    const beta1: Build = { type: "release", version: "5.0.0-beta.1" };
    const newer = ["python-regex", "icu", "boost-regex"];
    expect(dialectsOf(beta1)).toEqual([
      "javascript",
      "java",
      "dotnet",
      "pcre",
      "python",
      "ruby",
      "perl",
    ]);
    for (const build of [
      { type: "release", version: "5.0.0-beta.2" },
      { type: "release", version: "5.0.0" },
      dev,
    ] satisfies Build[]) {
      expect(dialectsOf(build)).toEqual(expect.arrayContaining(newer));
    }
    expect(dialectsOf({ type: "release", version: "4.6.2" })).toEqual([
      "javascript",
    ]);
    // A dialect that the build does not have falls back to the default one.
    expect(dialectOf({ dialect: "icu" }, beta1)).toBe("javascript");
    expect(dialectOf({ dialect: "icu" }, dev)).toBe("icu");
    expect(
      parseParams({ dialect: "boost-regex", dialectType: "u32regex" }, beta1)
        .dialect,
    ).toEqual({ name: "javascript" });
  });

  test("hides the settings newer than the release", () => {
    const beta2: Build = { type: "release", version: "5.0.0-beta.2" };
    const names = (build: Build, dialect: string) =>
      paramsOf(build, dialect).map(({ name }) => name);
    for (const dialect of ["javascript", "java", "icu"]) {
      expect(names(beta2, dialect)).toContain("dialect");
      expect(names(beta2, dialect)).not.toContain("dialectUsage");
      expect(
        names({ type: "release", version: "5.0.0-beta.3" }, dialect),
      ).toContain("dialectUsage");
      expect(
        parseParams({ dialect, dialectUsage: "full-match" }, beta2).dialect,
      ).toEqual({ name: dialect });
    }
  });

  test("hides the values of the settings newer than the release", () => {
    const beta3: Build = { type: "release", version: "5.0.0-beta.3" };
    const usages = (build: Build, dialect: string) => {
      const usage = paramsOf(build, dialect).find(
        ({ name }) => name === "dialectUsage",
      );
      return usage && selectValues(usage, dialect);
    };
    expect(usages(beta3, "javascript")).toEqual(["match", "match-loop"]);
    expect(usages(beta3, "java")).toEqual([
      "match",
      "prefix-match",
      "full-match",
      "match-loop",
      "prefix-match-loop",
    ]);
    expect(usages(beta3, "perl")).toBeUndefined();
    for (const dialect of ["javascript", "java", "perl"]) {
      const beta4: Build = { type: "release", version: "5.0.0-beta.4" };
      expect(usages(beta4, dialect)).toEqual(usages(dev, dialect));
    }
    // A value that the build does not have falls back to the first one that it has.
    for (const dialectUsage of [undefined, "auto", "contiguous-match-loop"]) {
      expect(
        parseParams({ dialect: "java", dialectUsage }, beta3).dialect,
      ).toEqual({ name: "java", usage: "match" });
    }
    // A renamed value has its former name in the release.
    const former = { name: "java", usage: "prefix-match-loop" };
    expect(parseParams(formValues({ dialect: former }), beta3).dialect).toEqual(
      former,
    );
    expect(
      parseParams({ dialect: "perl", dialectUsage: "match-loop" }, beta3)
        .dialect,
    ).toEqual({ name: "perl", utf8: true, source: "literal" });
  });

  test("hides the parameters of the other dialects", () => {
    const names = (dialect?: string) =>
      paramsOf(dev, dialect).map(({ name }) => name);
    expect(names()).not.toContain("dialectType");
    expect(names()).not.toContain("dialectSource");
    expect(names("python")).toContain("dialectType");
    expect(names("python")).not.toContain("dialectEncoding");
    expect(names("python-regex")).toContain("dialectType");
    expect(names("boost-regex")).toContain("dialectType");
    expect(names("ruby")).toContain("dialectEncoding");
    expect(names("perl")).toEqual(
      expect.arrayContaining(["dialectUtf8", "dialectSource"]),
    );
    expect(names("perl")).not.toContain("dialectEncoding");
    expect(names()).toContain("dialectUsage");
    expect(names("java")).toContain("dialectUsage");
    expect(names("boost-regex")).toContain("dialectUsage");
    expect(names("perl")).toContain("dialectUsage");
  });
});

describe("byCategory", () => {
  test("groups the parameters without the empty categories", () => {
    const groups = (mode: Mode) => byCategory(paramsOf(dev, "perl", mode));
    expect(groups("check").map(([title]) => title)).toEqual([
      "General",
      "Runtime-Attack Verification",
      "Automaton Checker",
      "Fuzz Checker",
    ]);
    expect(groups("repair").map(([title]) => title)).toEqual([
      "General",
      "Repair",
      "Automaton Checker",
      "Fuzz Checker",
    ]);
    const [, general] = groups("check")[0]!;
    expect(general.map(({ name }) => name)).toEqual([
      "checker",
      "logger",
      "timeout",
      "dialect",
      "dialectUsage",
      "dialectUtf8",
      "dialectSource",
      "alphabetRepresentative",
    ]);
  });
});

describe("isPromoted", () => {
  test("chooses the dialect, its settings, the timeout and the runtime-attack verification", () => {
    expect(
      paramsOf(dev, "perl")
        .filter(isPromoted)
        .map(({ name }) => name),
    ).toEqual([
      "timeout",
      "dialect",
      "dialectUsage",
      "dialectUtf8",
      "dialectSource",
      "runtimeAttack",
      "runtimeAttackTimeout",
    ]);
    expect(
      paramsOf(dev, "go", "repair")
        .filter(isPromoted)
        .map(({ name }) => name),
    ).toContain("repairTimeout");
  });
});

describe("USAGE_LABELS", () => {
  test("explains every usage other than auto", () => {
    const usage = params.find(({ name }) => name === "dialectUsage")!;
    const usages = usage.dialects!.flatMap((dialect) =>
      selectValues(usage, dialect),
    );
    for (const value of new Set(usages)) {
      if (value !== "auto") expect(USAGE_LABELS).toHaveProperty(value);
    }
  });
});

describe("selectValues", () => {
  test("gives the choices for the dialect", () => {
    const param = (name: string) => params.find((p) => p.name === name)!;
    expect(selectValues(param("dialect"), "perl")).toEqual([
      "javascript",
      "java",
      "dotnet",
      "pcre",
      "python",
      "python-regex",
      "ruby",
      "perl",
      "icu",
      "boost-regex",
    ]);
    expect(selectValues(param("dialectEncoding"), "ruby")).toEqual([
      "UTF-8",
      "ASCII-8BIT",
    ]);
    expect(selectValues(param("dialectEncoding"), "javascript")).toEqual([]);
    for (const dialect of ["javascript", "perl"]) {
      expect(selectValues(param("dialectUsage"), dialect)).toEqual([
        "auto",
        "match",
        "match-loop",
      ]);
    }
    expect(selectValues(param("dialectUsage"), "ruby")).toEqual([
      "auto",
      "match",
      "prefix-match",
      "match-loop",
      "contiguous-match-loop",
    ]);
    for (const dialect of ["icu", "boost-regex"]) {
      expect(selectValues(param("dialectUsage"), dialect)).toEqual([
        "auto",
        "match",
        "prefix-match",
        "full-match",
        "match-loop",
        "contiguous-match-loop",
      ]);
    }
    expect(selectValues(param("dialectType"), "python")).toEqual([
      "str",
      "bytes",
    ]);
    expect(selectValues(param("dialectType"), "boost-regex")).toEqual([
      "char",
      "u32regex",
    ]);
    expect(selectValues(param("dialectSource"), "perl")).toEqual([
      "literal",
      "string",
    ]);
    expect(selectValues(param("dialectUtf8"), "perl")).toEqual([
      "true",
      "false",
    ]);
    expect(selectValues(param("checker"), "perl")).toEqual([
      "auto",
      "fuzz",
      "automaton",
    ]);
  });
});

describe("titleOf", () => {
  test("gives the title of the dialect's setting", () => {
    const param = (name: string) => params.find((p) => p.name === name)!;
    expect(titleOf(param("dialectType"), "python")).toBe("Python Type");
    expect(titleOf(param("dialectType"), "python-regex")).toBe(
      "Python regex Type",
    );
    expect(titleOf(param("dialectType"), "boost-regex")).toBe(
      "Boost.Regex Type",
    );
    expect(titleOf(param("dialectUsage"), "boost-regex")).toBe("Usage");
    expect(titleOf(param("timeout"), "boost-regex")).toBe("Timeout");
  });
});

describe("formValues", () => {
  test("converts the parameters back to the form values", () => {
    expect(
      formValues(parseParams({ dialect: "perl", timeout: "3000" }, dev)),
    ).toMatchObject({
      dialect: "perl",
      timeout: 3000,
      dialectUtf8: "true",
      dialectSource: "literal",
    });
    expect(formValues({ dialect: "python" })).toEqual({ dialect: "python" });
  });
});

describe("extract", () => {
  test("splits the source and the flags", () => {
    expect(extract("/a/")).toEqual({ source: "a", flags: "" });
    expect(extract("/a/gu")).toEqual({ source: "a", flags: "gu" });
    expect(extract("/a\\/b/")).toEqual({ source: "a\\/b", flags: "" });
    expect(extract("/[/]/u")).toEqual({ source: "[/]", flags: "u" });
  });

  test("rejects inputs that are not a regex literal", () => {
    expect(extract("")).toBeNull();
    expect(extract("a")).toBeNull();
    expect(extract("/")).toBeNull();
    expect(extract("/a")).toBeNull();
  });
});

describe("DIALECT_TITLES", () => {
  test("names every dialect of the select", () => {
    const dialect = params.find(({ name }) => name === "dialect")!;
    expect(Object.keys(DIALECT_TITLES).sort()).toEqual(
      selectValues(dialect, "javascript").sort(),
    );
    expect(DIALECT_TITLES["dotnet"]).toBe(".NET");
  });
});
