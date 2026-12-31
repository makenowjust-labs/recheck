import { citations } from "./citations";

const element = (tagName: string, value: string) => ({
  type: "element",
  tagName,
  properties: {},
  children: [{ type: "text", value }],
});

const run = (...paragraphs: string[]) =>
  transform(paragraphs.map((value) => element("p", value)));

const transform = async (children: ReturnType<typeof element>[]) => {
  const tree = { type: "root", children };
  const [[cite, options], bibliography] = citations(
    process.cwd(),
    "references.bib",
  ) as any;
  await cite(options)(tree, { data: {} });
  bibliography()(tree);
  return JSON.stringify(tree);
};

describe("citations", () => {
  test("links a citation to its entry in the list", async () => {
    const tree = await run("Up to 10% [@davis-2020].", "[^ref]");
    expect(tree).toContain('"href":"#bib-davis-2020"');
    expect(tree).toContain('"tagName":"ul"');
    expect(tree).toMatch(/"tagName":"li","properties":{[^}]*"bib-davis-2020"/);
  });

  test("makes the URL of an entry a link", async () => {
    expect(await run("[@weber-1991]")).toContain(
      '"href":"https://doi.org/10.1016/0304-3975(91)90381-B"',
    );
  });

  test("leaves a page without citations as it is", async () => {
    expect(await run("Mail to foo@example.com.")).not.toContain("refs");
  });

  test("leaves code as it is", async () => {
    expect(await transform([element("code", "[@-Z]")])).toContain("[@-Z]");
  });

  test("fails on an unknown key", async () => {
    await expect(run("[@davis-2020; @nobody-2020]")).rejects.toThrow(
      "Unknown citation: [@davis-2020; @nobody-2020]",
    );
  });
});
