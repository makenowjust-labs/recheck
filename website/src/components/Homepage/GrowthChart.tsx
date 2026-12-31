import CodeBlock from '@theme/CodeBlock';
import clsx from 'clsx';
import React, { useEffect, useRef, useState } from 'react';

import playgroundStyles from '../Playground/Playground.module.css';

import styles from './Homepage.module.css';

const CODE = String.raw`('a'.repeat(n) + '!').match(/^(\w+\s?)+$/)`;

/** The matching times of `CODE` in milliseconds, which are the medians of 5 runs on Node.js v26.15.1. */
const TIMES = [7, 14, 28, 55, 112, 220, 439, 883, 1755, 3574];
const MIN_N = 20;
const MAX_N = MIN_N + TIMES.length - 1;

const MIN_DURATION = 200;
const DURATIONS = TIMES.map(time => Math.max(time, MIN_DURATION));
const RUN_DURATION = DURATIONS.reduce((sum, duration) => sum + duration, 0);

const MAX_TIME = 4000;
const TICKS = [1000, 2000, 3000, 4000];

const WIDTH = 400;
const HEIGHT = 200;
const LEFT = 48;
const TOP = 8;
const BOTTOM = 22;
const PLOT_HEIGHT = HEIGHT - TOP - BOTTOM;
const STEP = (WIDTH - LEFT) / TIMES.length;
const BAR_WIDTH = STEP * 0.7;

const yOf = (time: number): number => TOP + PLOT_HEIGHT * (1 - time / MAX_TIME);

const formatTime = (time: number): string => `${(time / 1000).toFixed(2)} s`;

/** Returns the heights of the bars in milliseconds at the elapsed time, whose last one may be still growing. */
const barsAt = (elapsed: number): number[] => {
  const bars = [];
  let start = 0;
  for (const [index, duration] of DURATIONS.entries()) {
    if (elapsed < start) break;
    bars.push(TIMES[index] * Math.min((elapsed - start) / duration, 1));
    start += duration;
  }
  return bars;
};

/** Replays once how the matching time grows with the length of the input. */
const GrowthChart: React.FC = () => {
  const ref = useRef<HTMLElement>(null);
  const [elapsed, setElapsed] = useState(RUN_DURATION);
  const [isVisible, setIsVisible] = useState(false);
  const isPlaying = isVisible && elapsed < RUN_DURATION;

  useEffect(() => {
    if (!window.matchMedia('(prefers-reduced-motion: reduce)').matches) setElapsed(0);
    const observer = new IntersectionObserver(([entry]) => setIsVisible(entry.isIntersecting), { threshold: 0.5 });
    observer.observe(ref.current!);
    return () => observer.disconnect();
  }, []);

  useEffect(() => {
    if (!isPlaying) return;
    let last = performance.now();
    let frame = requestAnimationFrame(function tick(now) {
      const delta = Math.max(now - last, 0);
      last = now;
      setElapsed(elapsed => Math.min(elapsed + delta, RUN_DURATION));
      frame = requestAnimationFrame(tick);
    });
    return () => cancelAnimationFrame(frame);
  }, [isPlaying]);

  const bars = barsAt(elapsed);

  return (
    <figure className={clsx('card', styles.chart)} ref={ref}>
      <div className="card__header">
        <h3 className={playgroundStyles.cardHeading}>Matching time</h3>
      </div>
      <div className="card__body">
        <p className={styles.chartValue}>
          <span>n = {MIN_N + bars.length - 1}</span>
          <span>{formatTime(bars.at(-1)!)}</span>
        </p>
        <svg
          viewBox={`0 0 ${WIDTH} ${HEIGHT}`}
          role="img"
          aria-label={`The matching time doubles with each additional character, from ${formatTime(TIMES[0])} for n = ${MIN_N} to ${formatTime(TIMES.at(-1)!)} for n = ${MAX_N}.`}
        >
          {TICKS.map(tick => (
            <g key={tick}>
              <line className={styles.chartLine} x1={LEFT} x2={WIDTH} y1={yOf(tick)} y2={yOf(tick)} />
              <text x={LEFT - 6} y={yOf(tick)} textAnchor="end" dominantBaseline="middle">
                {tick / 1000} s
              </text>
            </g>
          ))}
          {TIMES.map((_, index) => (
            <text key={index} x={LEFT + STEP * (index + 0.5)} y={HEIGHT - 6} textAnchor="middle">
              {MIN_N + index}
            </text>
          ))}
          {bars.map((time, index) => (
            <rect
              key={index}
              className={clsx(styles.chartBar, time < TIMES[index] && styles.chartBarRunning)}
              x={LEFT + STEP * index + (STEP - BAR_WIDTH) / 2}
              y={yOf(time)}
              width={BAR_WIDTH}
              height={TOP + PLOT_HEIGHT - yOf(time)}
            />
          ))}
          <line className={styles.chartLine} x1={LEFT} x2={WIDTH} y1={yOf(0)} y2={yOf(0)} />
        </svg>
        <CodeBlock className={styles.chartCode} language="js">
          {CODE}
        </CodeBlock>
      </div>
      <figcaption className={clsx('card__footer', styles.chartFooter)}>Measured on Node.js</figcaption>
    </figure>
  );
};

export default GrowthChart;
