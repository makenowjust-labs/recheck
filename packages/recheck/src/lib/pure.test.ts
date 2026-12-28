import * as pure from "./pure";

test("check", () => {
  expect(pure.check("^(a|a)+$", "").status).toBe("vulnerable");
  expect(pure.check("\ud800", "").source).toBe("\ud800");
});
