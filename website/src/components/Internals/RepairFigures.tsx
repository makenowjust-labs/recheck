import React from 'react';

import Flowchart from './Flowchart';

export const RepairFlow: React.FC = () => (
  <Flowchart
    width={480}
    height={440}
    boxes={[
      { x: 115, y: 30, width: 200, text: 'Check the original' },
      { x: 390, y: 30, text: 'safe', kind: 'safe' },
      { x: 115, y: 125, width: 200, text: 'Make the examples' },
      { x: 115, y: 220, width: 200, text: 'Edit around the hotspot' },
      { x: 115, y: 315, width: 200, text: 'Test on the examples' },
      { x: 390, y: 315, width: 150, text: 'Check the edited' },
      { x: 390, y: 410, width: 150, text: 'Compare matches' },
      { x: 115, y: 410, width: 150, text: 'Repaired pattern', kind: 'data' },
    ]}
    edges={[
      {
        points: [
          [215, 30],
          [366, 30],
        ],
        label: { x: 282, y: 18, text: 'no attack' },
      },
      {
        points: [
          [115, 52],
          [115, 101],
        ],
        label: { x: 123, y: 76, text: 'vulnerable', anchor: 'start' },
      },
      {
        points: [
          [115, 147],
          [115, 196],
        ],
      },
      {
        points: [
          [115, 242],
          [115, 291],
        ],
        label: { x: 123, y: 266, text: 'edited ones', anchor: 'start' },
      },
      {
        points: [
          [215, 315],
          [313, 315],
        ],
        label: { x: 262, y: 303, text: 'same results' },
      },
      {
        points: [
          [390, 293],
          [390, 220],
          [217, 220],
        ],
        label: { x: 382, y: 256, text: 'better, but not safe', anchor: 'end' },
      },
      {
        points: [
          [390, 337],
          [390, 386],
        ],
        label: { x: 382, y: 362, text: 'safe', anchor: 'end' },
      },
      {
        points: [
          [315, 410],
          [192, 410],
        ],
      },
    ]}
    description="The original is checked, and needs no repair if it is safe. If it is vulnerable, the examples are made from it, and it is edited around the hotspot. The edited ones that give the same results on the examples are checked. A better one that is not safe yet is edited again, and the matches of a safe one are compared with the original."
  >
    The flow of a repair
  </Flowchart>
);
