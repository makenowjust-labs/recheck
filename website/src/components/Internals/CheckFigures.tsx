import React from 'react';

import Flowchart from './Flowchart';

export const CheckFlow: React.FC = () => (
  <Flowchart
    width={480}
    height={390}
    boxes={[
      { x: 95, y: 30, width: 150, text: 'Read the pattern' },
      { x: 95, y: 125, width: 150, text: 'Automaton checker' },
      { x: 385, y: 125, width: 150, text: 'Fuzz checker' },
      { x: 240, y: 240, width: 126, text: 'Runtime attack', kind: 'optional' },
      { x: 45, y: 355, text: 'safe', kind: 'safe' },
      { x: 240, y: 355, text: 'vulnerable', kind: 'vulnerable' },
      { x: 435, y: 355, text: 'safe', kind: 'safe' },
    ]}
    edges={[
      {
        points: [
          [95, 52],
          [95, 102],
        ],
      },
      {
        points: [
          [170, 116],
          [309, 116],
        ],
        label: { x: 238, y: 104, text: 'cannot decide' },
      },
      {
        points: [
          [125, 147],
          [125, 240],
          [176, 240],
        ],
        label: { x: 132, y: 190, text: 'attack', anchor: 'start' },
      },
      {
        points: [
          [355, 147],
          [355, 240],
          [304, 240],
        ],
        label: { x: 348, y: 190, text: 'attack', anchor: 'end' },
      },
      {
        points: [
          [240, 218],
          [240, 136],
          [309, 136],
        ],
        label: { x: 247, y: 152, text: 'refuted', anchor: 'start' },
      },
      {
        points: [
          [240, 262],
          [240, 341],
        ],
        label: { x: 248, y: 296, text: 'confirmed', anchor: 'start' },
      },
      {
        points: [
          [45, 147],
          [45, 341],
        ],
        label: { x: 53, y: 296, text: 'no attack', anchor: 'start' },
      },
      {
        points: [
          [435, 147],
          [435, 341],
        ],
        label: { x: 427, y: 296, text: 'no attack', anchor: 'end' },
      },
    ]}
    description="A pattern is read, and goes to the automaton checker, or to the fuzz checker when the automaton checker cannot decide. An attack of either checker goes to the runtime attack. If it is confirmed, the result is vulnerable. If it is refuted, the fuzz checker looks for another attack. If a checker finds no attack, the result is safe."
  >
    The flow of a check, where the runtime attack runs only when it is enabled
  </Flowchart>
);
