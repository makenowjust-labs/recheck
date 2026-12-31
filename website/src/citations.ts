import rehypeCitation from "rehype-citation";

type Node = {
  type: string;
  tagName?: string;
  value?: string;
  properties?: Record<string, unknown>;
  children?: Node[];
};

const texts = (node: Node): Node[] => {
  if (node.type === "text") return [node];
  if (node.tagName === "code") return [];
  return (node.children ?? []).flatMap(texts);
};

const linkUrls = (node: Node): Node[] => {
  if (node.type !== "text")
    return [{ ...node, children: node.children?.flatMap(linkUrls) }];
  return node
    .value!.split(/(https?:\/\/\S+)/)
    .filter((value) => value !== "")
    .map((value) => {
      const text = { type: "text", value };
      if (!/^https?:/.test(value)) return text;
      return {
        type: "element",
        tagName: "a",
        properties: { href: value },
        children: [text],
      };
    });
};

const toList = (node: Node): Node => {
  if (node.properties?.id !== "refs")
    return { ...node, children: node.children?.map(toList) };
  const entries = node.children!.filter(({ type }) => type === "element");
  return {
    ...node,
    tagName: "ul",
    children: entries.flatMap(linkUrls).map((entry) => ({
      ...entry,
      tagName: "li",
    })),
  };
};

/** Makes the bibliography a list with links, and fails on a citation whose key is not in the bibliography. */
const rehypeBibliography = () => (tree: Node) => {
  for (const { value } of texts(tree)) {
    const unknown = /\[[^\]]*@[\w-]+[^\]]*\]/.exec(value!);
    if (unknown) throw new Error(`Unknown citation: ${unknown[0]}`);
  }
  tree.children = tree.children?.map(toList);
};

/** The rehype plugins for the citations of a BibTeX file, such as `[@davis-2020]`. */
export const citations = (path: string, bibliography: string) => [
  [rehypeCitation, { path, bibliography, linkCitations: true }],
  rehypeBibliography,
];
