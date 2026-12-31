import clsx from 'clsx';
import React, { useId } from 'react';

import styles from './Diagram.module.css';

export interface DiagramNode {
  id: string;
  x: number;
  y: number;
  label: string;
  isInitial?: boolean;
  isAccepting?: boolean;
  isFaded?: boolean;
  /** The text at the upper right of the node, which is not faded. */
  note?: string;
}

export interface DiagramEdge {
  from: string;
  to: string;
  label?: string;
  /** How far the edge bends to its left, or the angle of a loop in degrees, where 90 is above the node. */
  bend?: number;
  /** Which of the two choices of the matching the edge is, shown by its color. */
  choice?: 'first' | 'second';
  isFaded?: boolean;
}

export interface DiagramProps {
  width: number;
  height: number;
  radius?: number;
  nodes: readonly DiagramNode[];
  edges: readonly DiagramEdge[];
  description: string;
  children?: React.ReactNode;
}

interface Point {
  x: number;
  y: number;
}

const LABEL_GAP = 13;

const polar = ({ x, y }: Point, length: number, degrees: number): Point => {
  const angle = (degrees * Math.PI) / 180;
  return { x: x + length * Math.cos(angle), y: y - length * Math.sin(angle) };
};

const towards = (from: Point, to: Point, length: number): Point => {
  const ratio = length / Math.hypot(to.x - from.x, to.y - from.y);
  return { x: from.x + (to.x - from.x) * ratio, y: from.y + (to.y - from.y) * ratio };
};

const show = ({ x, y }: Point): string => `${x.toFixed(1)} ${y.toFixed(1)}`;

/** Returns the path of an edge and the position of its label. */
const route = (from: Point, to: Point, bend: number, radius: number): { path: string; label: Point } => {
  if (from === to) {
    const start = polar(from, radius, bend + 28);
    const end = polar(from, radius + 2, bend - 28);
    const control1 = polar(from, radius * 3.4, bend + 32);
    const control2 = polar(from, radius * 3.4, bend - 32);
    return {
      path: `M ${show(start)} C ${show(control1)}, ${show(control2)}, ${show(end)}`,
      label: polar(from, radius * 2.55 + LABEL_GAP, bend),
    };
  }

  const length = Math.hypot(to.x - from.x, to.y - from.y);
  const normal = { x: (to.y - from.y) / length, y: -(to.x - from.x) / length };
  const middle = { x: (from.x + to.x) / 2, y: (from.y + to.y) / 2 };
  const control = { x: middle.x + normal.x * bend * 2, y: middle.y + normal.y * bend * 2 };
  const start = towards(from, control, radius);
  const end = towards(to, control, radius + 2);
  const side = bend < 0 ? -1 : 1;
  return {
    path: `M ${show(start)} Q ${show(control)}, ${show(end)}`,
    label: {
      x: middle.x + normal.x * (bend + side * LABEL_GAP),
      y: middle.y + normal.y * (bend + side * LABEL_GAP),
    },
  };
};

/** Draws a graph such as an automaton or a tree. */
const Diagram: React.FC<DiagramProps> = ({ width, height, radius = 18, nodes, edges, description, children }) => {
  const arrow = useId();
  const nodesById = new Map(nodes.map(node => [node.id, node]));

  return (
    <figure className={styles.diagram}>
      <svg viewBox={`0 0 ${width} ${height}`} style={{ maxWidth: width }} role="img" aria-label={description}>
        <defs>
          {(['plain', 'first', 'second'] as const).map(kind => (
            <marker
              key={kind}
              id={`${arrow}-${kind}`}
              viewBox="0 0 8 8"
              refX="7"
              refY="4"
              markerWidth="7"
              markerHeight="7"
              orient="auto"
            >
              <path className={clsx(styles.arrow, styles[kind])} d="M 0 0 L 8 4 L 0 8 z" />
            </marker>
          ))}
        </defs>
        {nodes
          .filter(node => node.isInitial)
          .map(({ id, x, y }) => (
            <path
              key={id}
              className={styles.edge}
              d={`M ${x - radius - 26} ${y} H ${x - radius - 2}`}
              markerEnd={`url(#${arrow}-plain)`}
            />
          ))}
        {edges.map(({ from, to, label, bend = 0, choice, isFaded }, index) => {
          const { path, label: position } = route(nodesById.get(from)!, nodesById.get(to)!, bend, radius);
          return (
            <g key={index} className={clsx(choice && styles[choice], isFaded && styles.faded)}>
              <path className={styles.edge} d={path} markerEnd={`url(#${arrow}-${choice ?? 'plain'})`} />
              {label && <text {...position}>{label}</text>}
            </g>
          );
        })}
        {nodes.map(({ id, x, y, label, isAccepting, isFaded }) => (
          <g key={id} className={clsx(isFaded && styles.faded)}>
            <circle className={styles.node} cx={x} cy={y} r={radius} />
            {isAccepting && <circle className={styles.node} cx={x} cy={y} r={radius - 3.5} />}
            <text x={x} y={y}>
              {label}
            </text>
          </g>
        ))}
        {nodes
          .filter(node => node.note)
          .map(({ id, x, y, note }) => (
            <text key={id} className={styles.note} x={x + radius} y={y - radius}>
              {note}
            </text>
          ))}
      </svg>
      <figcaption>{children}</figcaption>
    </figure>
  );
};

export default Diagram;
