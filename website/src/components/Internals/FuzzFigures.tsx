import React from 'react';

import Diagram from './Diagram';
import Flowchart from './Flowchart';
import StringFigure from './StringFigure';

import type { DiagramProps } from './Diagram';

export const FuzzFlow: React.FC = () => (
  <Flowchart
    width={480}
    height={370}
    boxes={[
      { x: 110, y: 30, width: 190, text: 'Find an upper bound' },
      { x: 110, y: 125, width: 190, text: 'Make the first strings' },
      { x: 110, y: 220, width: 190, text: 'Run them on the VM' },
      { x: 110, y: 335, width: 190, text: 'Confirm the attack' },
      { x: 395, y: 30, text: 'safe', kind: 'safe' },
      { x: 395, y: 220, width: 160, text: 'Change the strings' },
      { x: 395, y: 335, text: 'vulnerable', kind: 'vulnerable' },
    ]}
    edges={[
      {
        points: [
          [205, 30],
          [371, 30],
        ],
        label: { x: 280, y: 18, text: 'linear' },
      },
      {
        points: [
          [110, 52],
          [110, 101],
        ],
        label: { x: 118, y: 76, text: 'not linear', anchor: 'start' },
      },
      {
        points: [
          [110, 147],
          [110, 196],
        ],
      },
      {
        points: [
          [205, 210],
          [313, 210],
        ],
        label: { x: 258, y: 197, text: 'slow strings' },
      },
      {
        points: [
          [315, 230],
          [207, 230],
        ],
        label: { x: 260, y: 243, text: 'new strings' },
      },
      {
        points: [
          [395, 198],
          [395, 46],
        ],
        label: { x: 387, y: 125, text: 'no attack found', anchor: 'end' },
      },
      {
        points: [
          [110, 242],
          [110, 311],
        ],
        label: { x: 118, y: 277, text: 'more than linear growth', anchor: 'start' },
      },
      {
        points: [
          [205, 335],
          [347, 335],
        ],
        label: { x: 268, y: 323, text: 'confirmed' },
      },
    ]}
    description="The fuzz checker finds an upper bound, and the result is safe if it is linear. Otherwise, it makes the first strings, runs them on the VM, and changes the slow strings to run them again. When the steps of a string grow more than linearly, it confirms the attack, and the result is vulnerable. If no attack is found, the result is safe."
  >
    The flow of the fuzz checker
  </Flowchart>
);

export const RepetitionString: React.FC = () => (
  <StringFigure
    rows={[
      {
        label: 'sequence',
        cells: [{ text: 'x' }, { text: '×n', repeats: 2 }, { text: 'a' }, { text: 'b' }, { text: '!' }],
      },
      { label: 'n = 1', cells: [...'xab!'].map(text => ({ text })) },
      { label: 'n = 2', cells: [...'xabab!'].map(text => ({ text })) },
      { label: 'n = 3', cells: [...'xababab!'].map(text => ({ text })) },
    ]}
    description="A sequence of x, a repetition of the next two characters, a, b and an exclamation mark. It stands for xab! for n = 1, xabab! for n = 2, and xababab! for n = 3."
  >
    One sequence stands for the strings of every <i>n</i>
  </StringFigure>
);

export const Crossover: React.FC = () => (
  <StringFigure
    rows={[
      {
        label: 'parent 1',
        cut: 3,
        cells: [{ text: 'x' }, { text: '×n', repeats: 1 }, { text: 'a' }, { text: '!' }],
      },
      {
        label: 'parent 2',
        cut: 1,
        cells: [
          { text: 'y', isOther: true },
          { text: '×n', repeats: 1, isOther: true },
          { text: 'b', isOther: true },
          { text: ';', isOther: true },
        ],
      },
      {
        label: 'child 1',
        cells: [
          { text: 'x' },
          { text: '×n', repeats: 1 },
          { text: 'a' },
          { text: '×n', repeats: 1, isOther: true },
          { text: 'b', isOther: true },
          { text: ';', isOther: true },
        ],
      },
      { label: 'child 2', cells: [{ text: 'y', isOther: true }, { text: '!' }] },
    ]}
    description="Two parents, x a^n ! and y b^n ;, are cut and joined into two children, x a^n b^n ; and y !."
  >
    A crossover joins the repetitions of two strings
  </StringFigure>
);

export const TinyEDA: React.FC = () => (
  <Diagram
    width={270}
    height={180}
    nodes={[
      { id: 'q0', x: 115, y: 90, label: 'q' },
      { id: 'q1', x: 230, y: 35, label: '' },
      { id: 'q2', x: 230, y: 145, label: '' },
      { id: 'p1', x: 25, y: 35, label: '' },
      { id: 'p2', x: 25, y: 145, label: '' },
    ]}
    edges={[
      { from: 'q0', to: 'q1', label: 'a' },
      { from: 'q1', to: 'q2', label: '⋯' },
      { from: 'q2', to: 'q0', label: 'b' },
      { from: 'q0', to: 'p1', label: 'a' },
      { from: 'p2', to: 'q0', label: 'b' },
    ]}
    description="A state q with a loop that leaves it by a and comes back by b, and with another transition out by a and another one in by b."
  >
    A tiny EDA: a loop on <i>q</i>, with another way out by <i>a</i> and another way in by <i>b</i>
  </Diagram>
);

export const TinyIDA: React.FC = () => (
  <Diagram
    width={530}
    height={130}
    nodes={[
      { id: 'q', x: 115, y: 95, label: 'q' },
      { id: 'q1', x: 215, y: 95, label: '' },
      { id: 'q2', x: 315, y: 95, label: '' },
      { id: 'r', x: 415, y: 95, label: 'r' },
      { id: 'p1', x: 115, y: 22, label: '' },
      { id: 'p2', x: 22, y: 95, label: '' },
      { id: 'p3', x: 508, y: 95, label: '' },
    ]}
    edges={[
      { from: 'q', to: 'q1', label: 'a' },
      { from: 'q1', to: 'q2', label: '⋯' },
      { from: 'q2', to: 'r', label: 'b' },
      { from: 'q', to: 'p1', label: 'a' },
      { from: 'p2', to: 'q', label: 'b' },
      { from: 'r', to: 'p3', label: 'a' },
    ]}
    description="A path from a state q to a state r that starts with a and ends with b. The state q has another transition out by a and one in by b, and the state r has a transition out by a."
  >
    A tiny IDA: a path from <i>q</i> to <i>r</i>, where both states are entered by <i>b</i> and left by <i>a</i>
  </Diagram>
);

/** Returns the tree of the steps from the position, where the subtree of a recorded state is skipped. */
const stepTree = (
  id: string,
  position: number,
  x: number,
  isFaded: boolean,
  isRecorded: boolean,
): Pick<DiagramProps, 'nodes' | 'edges'> => {
  const node = { id, x, y: 24 + 60 * position, label: `${position}`, isFaded };
  if (position === 4) return { nodes: [node], edges: [] };

  const isSkipped = isFaded || isRecorded;
  const width = 30 * 2 ** (3 - position);
  const first = stepTree(`${id}0`, position + 1, x - width, isSkipped, false);
  const second = stepTree(`${id}1`, position + 1, x + width, isSkipped, !isSkipped);
  return {
    nodes: [{ ...node, note: isRecorded ? `+${2 ** (5 - position) - 2}` : undefined }, ...first.nodes, ...second.nodes],
    edges: [
      { from: id, to: `${id}0`, isFaded: isSkipped, choice: isSkipped ? undefined : 'first' },
      { from: id, to: `${id}1`, isFaded: isSkipped, choice: isSkipped ? undefined : 'second' },
      ...first.edges,
      ...second.edges,
    ],
  };
};

export const MemoizedTree: React.FC = () => {
  const { nodes, edges } = stepTree('q', 1, 240, false, false);
  return (
    <Diagram
      width={490}
      height={286}
      radius={15}
      nodes={[{ id: 'root', x: 240, y: 24, label: '0' }, ...nodes]}
      edges={[{ from: 'root', to: 'q' }, ...edges]}
      description="The tree of the 15 steps on aaaa!. The 4 steps on the leftmost path and the 3 steps of the second choices on it are run. The subtrees under the second choices are dashed, and their roots have the recorded numbers of the steps, 2 and 6."
    >
      The steps on <code>aaaa!</code>, where the dashed ones are skipped by the memoization, and their numbers are added
      instead
    </Diagram>
  );
};
