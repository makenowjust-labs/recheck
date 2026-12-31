import clsx from 'clsx';
import React from 'react';

import styles from './StringFigure.module.css';

export interface StringCell {
  text: string;
  /** The number of the next cells that the cell repeats. */
  repeats?: number;
  /** Whether the cell comes from the second string. */
  isOther?: boolean;
}

export interface StringRow {
  label: string;
  cells: readonly StringCell[];
  /** The number of the cells before the cut. */
  cut?: number;
}

export interface StringFigureProps {
  rows: readonly StringRow[];
  description: string;
  children?: React.ReactNode;
}

const LEFT = 84;
const CELL = 34;
const HEIGHT = 28;
const ROW = 46;

/** Draws sequences of characters and repetitions, one for each row. */
const StringFigure: React.FC<StringFigureProps> = ({ rows, description, children }) => {
  const width = LEFT + CELL * Math.max(...rows.map(({ cells }) => cells.length)) + 8;
  const height = ROW * rows.length;

  return (
    <figure className={styles.string}>
      <svg viewBox={`0 0 ${width} ${height}`} style={{ maxWidth: width * 1.15 }} role="img" aria-label={description}>
        {rows.map(({ label, cells, cut }, row) => (
          <g key={row} transform={`translate(0 ${ROW * row + 6})`}>
            <text className={styles.label} x={LEFT - 14} y={HEIGHT / 2} textAnchor="end">
              {label}
            </text>
            {cells.map(({ text, repeats, isOther }, index) => {
              const x = LEFT + CELL * index;
              return (
                <g key={index}>
                  <rect
                    className={clsx(styles.cell, isOther && styles.other, repeats && styles.repetition)}
                    x={x}
                    width={CELL}
                    height={HEIGHT}
                  />
                  <text className={styles.text} x={x + CELL / 2} y={HEIGHT / 2} textAnchor="middle">
                    {text}
                  </text>
                  {repeats && (
                    <path
                      className={styles.range}
                      d={`M ${x + CELL + 3} ${HEIGHT + 3} v 4 h ${CELL * repeats - 6} v -4`}
                    />
                  )}
                </g>
              );
            })}
            {cut !== undefined && (
              <line className={styles.cut} x1={LEFT + CELL * cut} x2={LEFT + CELL * cut} y1={-5} y2={HEIGHT + 5} />
            )}
          </g>
        ))}
      </svg>
      <figcaption>{children}</figcaption>
    </figure>
  );
};

export default StringFigure;
