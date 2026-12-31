import clsx from "clsx";
import React from "react";

import styles from "./PerformanceV5.module.css";

const VERSIONS = ["v4.6.2", "v5.0.0"];

const CHECKERS = [
  {
    name: "Automaton checker",
    className: styles.automaton,
    textClassName: styles.onAutomaton,
    seconds: [216.2, 76.1],
  },
  {
    name: "Fuzz checker",
    className: styles.fuzz,
    textClassName: styles.onFuzz,
    seconds: [303.4, 51.3],
  },
];
const TOTAL_SECONDS = [519.7, 127.4];

const RANGES = ["< 10 ms", "10–100 ms", "100 ms–1 s", "> 1 s"];
const COUNTS = [
  {
    version: VERSIONS[0],
    className: styles.before,
    counts: [2, 2149, 551, 128],
  },
  {
    version: VERSIONS[1],
    className: styles.after,
    counts: [1584, 976, 259, 11],
  },
];

const WIDTH = 400;
const RADIUS = 4;
const GAP = 2;

const formatSeconds = (seconds: number): string => `${Math.round(seconds)} s`;
const formatCount = (count: number): string => count.toLocaleString("en-US");

const Legend: React.FC<{ items: { name: string; className: string }[] }> = ({
  items,
}) => (
  <ul className={styles.legend}>
    {items.map(({ name, className }) => (
      <li key={name}>
        <svg viewBox="0 0 10 10" aria-hidden="true">
          <rect className={className} width="10" height="10" rx="2" />
        </svg>
        {name}
      </li>
    ))}
  </ul>
);

const TotalTime: React.FC = () => {
  const left = 46;
  const barHeight = 24;
  const rowHeight = 44;
  const height = rowHeight * VERSIONS.length;
  const scale = (WIDTH - left - 44) / Math.max(...TOTAL_SECONDS);

  return (
    <svg
      viewBox={`0 0 ${WIDTH} ${height}`}
      role="img"
      aria-label={VERSIONS.map(
        (version, i) =>
          `${version} takes ${formatSeconds(TOTAL_SECONDS[i])} in total: ${CHECKERS.map(({ name, seconds }) => `${formatSeconds(seconds[i])} in the ${name.toLowerCase()}`).join(" and ")}.`,
      ).join(" ")}
    >
      {VERSIONS.map((version, i) => {
        const y = rowHeight * i + (rowHeight - barHeight) / 2;
        const middle = y + barHeight / 2;
        const [first, second] = CHECKERS.map(
          ({ seconds }) => seconds[i] * scale,
        );
        const end = left + first + second;
        return (
          <g key={version}>
            <text
              x={left - 8}
              y={middle}
              textAnchor="end"
              dominantBaseline="central"
            >
              {version}
            </text>
            <rect
              className={CHECKERS[0].className}
              x={left}
              y={y}
              width={first - GAP}
              height={barHeight}
            />
            <path
              className={CHECKERS[1].className}
              d={`M${left + first} ${y}H${end - RADIUS}q${RADIUS} 0 ${RADIUS} ${RADIUS}v${barHeight - 2 * RADIUS}q0 ${RADIUS} ${-RADIUS} ${RADIUS}H${left + first}z`}
            />
            {CHECKERS.map(({ name, seconds, textClassName }, j) => (
              <text
                key={name}
                className={textClassName}
                x={left + (j === 0 ? (first - GAP) / 2 : first + second / 2)}
                y={middle}
                textAnchor="middle"
                dominantBaseline="central"
              >
                {formatSeconds(seconds[i])}
              </text>
            ))}
            <text
              className={styles.value}
              x={end + 6}
              y={middle}
              dominantBaseline="central"
            >
              {formatSeconds(TOTAL_SECONDS[i])}
            </text>
          </g>
        );
      })}
      <line className={styles.axis} x1={left} x2={left} y1={0} y2={height} />
    </svg>
  );
};

const TimeDistribution: React.FC = () => {
  const height = 170;
  const top = 16;
  const bottom = 22;
  const barWidth = 24;
  const baseline = height - bottom;
  const step = WIDTH / RANGES.length;
  const scale =
    (baseline - top) / Math.max(...COUNTS.flatMap(({ counts }) => counts));

  return (
    <svg
      viewBox={`0 0 ${WIDTH} ${height}`}
      role="img"
      aria-label={RANGES.map(
        (range, i) =>
          `${range}: ${COUNTS.map(({ version, counts }) => `${formatCount(counts[i])} in ${version}`).join(", ")}.`,
      ).join(" ")}
    >
      {RANGES.map((range, i) => {
        const center = step * (i + 0.5);
        return (
          <g key={range}>
            {COUNTS.map(({ version, className, counts }, j) => {
              const x = center + (j === 0 ? -barWidth - GAP / 2 : GAP / 2);
              const barHeight = Math.max(counts[i] * scale, 1);
              const radius = Math.min(RADIUS, barHeight);
              return (
                <g key={version}>
                  <path
                    className={className}
                    d={`M${x} ${baseline}v${radius - barHeight}q0 ${-radius} ${radius} ${-radius}h${barWidth - 2 * radius}q${radius} 0 ${radius} ${radius}v${barHeight - radius}z`}
                  />
                  <text
                    className={styles.value}
                    x={j === 0 ? x + barWidth : x}
                    dx={j === 0 ? -barWidth / 2 : barWidth / 2}
                    y={baseline - barHeight - 5}
                    textAnchor="middle"
                  >
                    {formatCount(counts[i])}
                  </text>
                </g>
              );
            })}
            <text x={center} y={height - 6} textAnchor="middle">
              {range}
            </text>
          </g>
        );
      })}
      <line
        className={styles.axis}
        x1={0}
        x2={WIDTH}
        y1={baseline}
        y2={baseline}
      />
    </svg>
  );
};

/** Compares the check time of v5.0.0 with v4.6.2 on the regular expressions of RegExLib. */
const PerformanceV5: React.FC = () => (
  <figure className={clsx("card", styles.figure)}>
    <div className={clsx("card__body", styles.charts)}>
      <div>
        <p className={styles.title}>Total check time</p>
        <Legend items={CHECKERS} />
        <TotalTime />
      </div>
      <div>
        <p className={styles.title}>Regular expressions by check time</p>
        <Legend
          items={COUNTS.map(({ version, className }) => ({
            name: version,
            className,
          }))}
        />
        <TimeDistribution />
      </div>
    </div>
    <figcaption className={clsx("card__footer", styles.caption)}>
      The 2,830 regular expressions of RegExLib that both versions support,
      checked once by the JAR file, 8 at a time, on Linux (WSL) with an Intel
      Core i7-14700F
    </figcaption>
  </figure>
);

export default PerformanceV5;
