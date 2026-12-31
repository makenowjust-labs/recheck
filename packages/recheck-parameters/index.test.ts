import { defaults, propertiesFor, schema } from "./index.js";

const names = Object.keys(schema.properties);

describe("defaults", () => {
  test("takes the default of each parameter from the schema", () => {
    expect(Object.keys(defaults)).toEqual(names);
    expect(defaults.checker).toBe("auto");
    expect(defaults.dialect).toBe("javascript");
    expect(defaults.timeout).toBe(10000);
    expect(defaults.logger).toBeNull();
  });
});

describe("propertiesFor", () => {
  test("leaves out the parameters that the target excludes, in the schema order", () => {
    expect(propertiesFor("eslint-plugin").map(([name]) => name)).toEqual(
      names.filter(
        (name) =>
          ![
            "dialect",
            "logger",
            "repairAttackTimeout",
            "repairTimeout",
          ].includes(name),
      ),
    );
    expect(propertiesFor("playground").map(([name]) => name)).toEqual(
      names.filter(
        (name) => name !== "logger" && name !== "runtimeAttackCommand",
      ),
    );
  });

  test("returns the properties of the schema", () => {
    expect(propertiesFor("cli")).toContainEqual([
      "timeout",
      schema.properties["timeout"],
    ]);
  });
});

describe("x-categories", () => {
  test("has the category of every parameter, and no unused one", () => {
    const used = Object.values(schema.properties).map(
      (property) => property["x-category"],
    );
    expect([...new Set(used)].sort()).toEqual(
      Object.keys(schema["x-categories"]).sort(),
    );
  });
});
