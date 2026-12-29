import * as pure from "./pure";

test("check", () => {
  expect(pure.check("^(a|a)+$", "").status).toBe("vulnerable");
  expect(pure.check("\ud800", "").source).toBe("\ud800");
});

test("repair", () => {
  expect(
    pure.repair("^(\ud800+)+$", "u", { keep: "match-range" }),
  ).toMatchObject({ source: "^(\ud800+)+$", repaired: "^(\ud800)+$" });
});
