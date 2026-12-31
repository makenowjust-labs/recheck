import React, { useId } from 'react';

import styles from './Flowchart.module.css';

export interface FlowchartBox {
  /** The center of the box. */
  x: number;
  y: number;
  /** The width of the box, which a verdict does not have. */
  width?: number;
  text: string;
  kind?: 'step' | 'optional' | 'data' | 'safe' | 'vulnerable';
}

export interface FlowchartEdge {
  /** The corners of the edge, whose last one has the arrow. */
  points: readonly (readonly [number, number])[];
  label?: { x: number; y: number; text: string; anchor?: 'start' | 'middle' | 'end' };
}

export interface FlowchartProps {
  width: number;
  height: number;
  boxes: readonly FlowchartBox[];
  edges: readonly FlowchartEdge[];
  description: string;
  children?: React.ReactNode;
}

const BOX_HEIGHT = 44;

/** Draws a flowchart, where the steps have round ends, the data are rectangles, and the verdicts have no box. */
const Flowchart: React.FC<FlowchartProps> = ({ width, height, boxes, edges, description, children }) => {
  const arrow = useId();

  return (
    <figure className={styles.flowchart}>
      <svg viewBox={`0 0 ${width} ${height}`} style={{ maxWidth: width * 1.15 }} role="img" aria-label={description}>
        <defs>
          <marker id={arrow} viewBox="0 0 8 8" refX="7" refY="4" markerWidth="7" markerHeight="7" orient="auto">
            <path className={styles.arrow} d="M 0 0 L 8 4 L 0 8 z" />
          </marker>
        </defs>
        {edges.map(({ points, label }, index) => (
          <g key={index}>
            <polyline
              className={styles.edge}
              points={points.map(point => point.join(',')).join(' ')}
              markerEnd={`url(#${arrow})`}
            />
            {label && (
              <text className={styles.label} x={label.x} y={label.y} textAnchor={label.anchor ?? 'middle'}>
                {label.text}
              </text>
            )}
          </g>
        ))}
        {boxes.map(({ x, y, width: boxWidth, text, kind = 'step' }, index) => (
          <g key={index} className={styles[kind]}>
            {boxWidth && (
              <rect
                className={styles.box}
                x={x - boxWidth / 2}
                y={y - BOX_HEIGHT / 2}
                width={boxWidth}
                height={BOX_HEIGHT}
                rx={kind === 'data' ? 4 : BOX_HEIGHT / 2}
              />
            )}
            <text x={x} y={y} textAnchor="middle">
              {text}
            </text>
          </g>
        ))}
      </svg>
      <figcaption>{children}</figcaption>
    </figure>
  );
};

export default Flowchart;
