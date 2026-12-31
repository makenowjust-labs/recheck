import React from 'react';

import Diagram from './Diagram';

import type { DiagramEdge, DiagramNode } from './Diagram';

export const EDA: React.FC = () => (
  <Diagram
    width={260}
    height={110}
    nodes={[{ id: 'q', x: 130, y: 55, label: 'q' }]}
    edges={[
      { from: 'q', to: 'q', label: 'v', bend: 180 },
      { from: 'q', to: 'q', label: 'v', bend: 0 },
    ]}
    description="A state q with two different paths from q to q on the same string v."
  >
    EDA: two different paths from <i>q</i> to <i>q</i> on the same string <i>v</i>
  </Diagram>
);

export const IDA1: React.FC = () => (
  <Diagram
    width={280}
    height={130}
    nodes={[
      { id: 'r1', x: 70, y: 95, label: 'r₁' },
      { id: 's1', x: 210, y: 95, label: 's₁' },
    ]}
    edges={[
      { from: 'r1', to: 'r1', label: 'v₁', bend: 90 },
      { from: 'r1', to: 's1', label: 'v₁' },
      { from: 's1', to: 's1', label: 'v₁', bend: 90 },
    ]}
    description="Two states r1 and s1, where the string v1 loops on both of them and leads from r1 to s1."
  >
    IDA<sub>1</sub>, where the arrows are paths on the strings
  </Diagram>
);

export const IDA2: React.FC = () => (
  <Diagram
    width={560}
    height={130}
    nodes={[
      { id: 'r1', x: 70, y: 95, label: 'r₁' },
      { id: 's1', x: 210, y: 95, label: 's₁' },
      { id: 'r2', x: 350, y: 95, label: 'r₂' },
      { id: 's2', x: 490, y: 95, label: 's₂' },
    ]}
    edges={[
      { from: 'r1', to: 'r1', label: 'v₁', bend: 90 },
      { from: 'r1', to: 's1', label: 'v₁' },
      { from: 's1', to: 's1', label: 'v₁', bend: 90 },
      { from: 's1', to: 'r2', label: 'u₂' },
      { from: 'r2', to: 'r2', label: 'v₂', bend: 90 },
      { from: 'r2', to: 's2', label: 'v₂' },
      { from: 's2', to: 's2', label: 'v₂', bend: 90 },
    ]}
    description="A path from r1 through s1 and r2 to s2, where v1 loops on r1 and s1 and leads from r1 to s1, and v2 does the same on r2 and s2."
  >
    IDA<sub>2</sub>, where two of IDA<sub>1</sub> are connected by a path on <i>u</i>₂
  </Diagram>
);

export const NestedAutomaton: React.FC = () => (
  <Diagram
    width={460}
    height={190}
    nodes={[
      { id: '0', x: 70, y: 95, label: '0', isInitial: true },
      { id: '1', x: 220, y: 95, label: '1', isAccepting: true },
      { id: '2', x: 380, y: 95, label: '2', isAccepting: true },
    ]}
    edges={[
      { from: '0', to: '1', label: '\\w' },
      { from: '1', to: '1', label: '\\w (first)', bend: 90, choice: 'first' },
      { from: '1', to: '1', label: '\\w (second)', bend: 270, choice: 'second' },
      { from: '1', to: '2', label: '\\s', bend: 16 },
      { from: '2', to: '1', label: '\\w', bend: 16 },
    ]}
    description="State 0 goes to state 1 on a word character. State 1 has two loops on a word character, and goes to state 2 on a space. State 2 goes to state 1 on a word character."
  >
    The ordered NFA of <code>{'/^(\\w+\\s?)+$/'}</code>
  </Diagram>
);

const TREE_LEVELS = [
  { y: 24, xs: [130] },
  { y: 78, xs: [130] },
  { y: 132, xs: [70, 190] },
  { y: 186, xs: [40, 100, 160, 220] },
];

/** Builds the search tree on three word characters, where only the first choices are explored if the matching succeeds. */
const searchTree = (left: number, succeeds: boolean): { nodes: DiagramNode[]; edges: DiagramEdge[] } => {
  const nodes = TREE_LEVELS.flatMap(({ y, xs }, level) =>
    xs.map((x, index) => ({
      id: `${left}-${level}-${index}`,
      x: left + x,
      y,
      label: level === 0 ? '0' : '1',
      isFaded: succeeds && index > 0,
    })),
  );
  const edges = TREE_LEVELS.slice(1).flatMap(({ xs }, level) =>
    xs.map((_, index): DiagramEdge => ({
      from: `${left}-${level}-${level === 0 ? 0 : Math.floor(index / 2)}`,
      to: `${left}-${level + 1}-${index}`,
      choice: level === 0 || (succeeds && index > 0) ? undefined : index % 2 === 0 ? 'first' : 'second',
      isFaded: succeeds && index > 0,
    })),
  );
  return { nodes, edges };
};

export const SearchTrees: React.FC = () => {
  const failure = searchTree(0, false);
  const success = searchTree(280, true);
  return (
    <Diagram
      width={540}
      height={210}
      radius={15}
      nodes={[...failure.nodes, ...success.nodes]}
      edges={[...failure.edges, ...success.edges]}
      description="Two search trees of the same shape with 8 nodes. All the nodes are explored on aaa!, and only the 4 nodes on the leftmost path are explored on aaa."
    >
      The trees on <code>aaa!</code> (left) and <code>aaa</code> (right), where the two choices have the colors in the
      NFA, and the dashed nodes are never tried
    </Diagram>
  );
};
