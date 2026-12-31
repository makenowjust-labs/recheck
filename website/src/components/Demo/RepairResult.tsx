import Link from '@docusaurus/Link';
import React from 'react';

import Highlight from '../Highlight';
import styles from './Demo.module.css';
import { diffOf } from './edits';
import { extract } from './params';
import { encode } from './permalink';
import ResultCard, { Badge, CopyButton, Loading, LogRow, Permalink, Row } from './ResultCard';

import type { Match } from 'recheck';
import type { Keep, RepairSnapshot } from './permalink';

export const KEEP_LABELS: Record<Keep, string> = {
  all: 'The match and every capture',
  named: 'The match and the named captures',
  'match-range': 'The match',
  match: 'Only whether it matches',
};

// A string input is shown as a JSON string, which escapes the control characters, and units as code points.
const formatInput = (input: string | number[]): string =>
  typeof input === 'string'
    ? JSON.stringify(input)
    : `[${input.map((u) => `0x${u.toString(16).toUpperCase()}`).join(', ')}]`;

const formatCapture = (capture: [number, number] | null): string =>
  capture === null ? 'unset' : `${capture[0]}–${capture[1]}`;

// The range of the match is known only when it is kept, and comes first then.
const formatMatch = (kept: number[], match: Match | null): string =>
  match === null ? 'no match' : kept[0] === 0 ? formatCapture(match[0] ?? null) : 'match';

const captureName = (index: number): string => (index === 0 ? 'Match' : `Capture ${index}`);

const MatchTable: React.FC<{ kept: number[]; original: Match | null; repaired: Match | null }> = ({
  kept,
  original,
  repaired,
}) => (
  <table>
    <thead>
      <tr>
        <th />
        <th>Original</th>
        <th>Repaired</th>
      </tr>
    </thead>
    <tbody>
      {original === null || repaired === null ? (
        <tr>
          <td>Match</td>
          <td>{formatMatch(kept, original)}</td>
          <td>{formatMatch(kept, repaired)}</td>
        </tr>
      ) : (
        kept.map((index, i) => (
          <tr key={index}>
            <td>{captureName(index)}</td>
            <td>{formatCapture(original[i] ?? null)}</td>
            <td>{formatCapture(repaired[i] ?? null)}</td>
          </tr>
        ))
      )}
    </tbody>
  </table>
);

const complexityKind = (type: string): string =>
  type === 'exponential' ? 'danger' : type === 'polynomial' ? 'warning' : 'success';

const checkUrlOf = ({ build, params }: RepairSnapshot, repaired: string): string =>
  `/playground/#${encode({ v: 1, build, input: repaired, params }, 'input')}`;

const RepairRows: React.FC<{ snapshot: RepairSnapshot }> = ({ snapshot }) => {
  const { input, keep, result } = snapshot;
  const rows = [
    <Row title="Keep" key="keep">
      <p>{KEEP_LABELS[keep]}</p>
    </Row>,
  ];
  switch (result.status) {
    case 'invalid':
      rows.push(
        <Row title="Status" key="status">
          <Badge kind="secondary">invalid</Badge>
        </Row>,
      );
      break;
    case 'safe':
      rows.push(
        <Row title="Status" key="status">
          <Badge kind="info">safe</Badge>
        </Row>,
      );
      break;
    case 'unknown':
      rows.push(
        <Row title="Status" key="status">
          <Badge kind="secondary">unknown</Badge>
        </Row>,
      );
      if (result.error === null) {
        rows.push(
          <Row title="Error Kind" key="error-kind">
            <p>No edit makes the regular expression better.</p>
          </Row>,
        );
      } else {
        rows.push(
          <Row title="Error Kind" key="error-kind">
            <p>{result.error.kind}</p>
          </Row>,
        );
        if (result.error.message !== undefined) {
          rows.push(
            <Row title="Error Message" key="error-message">
              <p>{result.error.message}</p>
            </Row>,
          );
        }
      }
      break;
    case 'repaired': {
      const { source, flags } = extract(input) ?? { source: '', flags: '' };
      const repaired = `/${result.repaired}/${flags}`;
      const diff = result.changes === undefined ? null : diffOf(source, result.changes);
      const { comparison } = result;
      rows.push(
        <Row title="Status" key="status">
          <Badge kind="success">repaired</Badge>
          {result.isTimeout ? (
            <div className="alert alert--warning margin-bottom--md">
              The time ran out before the repair finished, so this is the best one so far. A longer Repair Timeout in
              Parameters may give a better one, or one that keeps more.
            </div>
          ) : null}
        </Row>,
        <Row title="Repaired" key="repaired">
          <pre>{repaired}</pre>
          <p className={styles.repairActions}>
            <CopyButton text={repaired} />
            <Link className="button button--sm button--secondary" to={checkUrlOf(snapshot, repaired)}>
              Check it
            </Link>
          </p>
        </Row>,
        ...(diff === null
          ? []
          : [
              <Row title="Diff" key="diff">
                <Highlight
                  source={diff.text}
                  flags={flags}
                  parts={diff.parts.map(({ start, end, kind }) => ({ start, end, className: styles[kind] }))}
                />
              </Row>,
            ]),
        <Row title="Kept" key="kept">
          <p>{result.kept.length === 0 ? KEEP_LABELS.match : result.kept.map(captureName).join(', ')}</p>
        </Row>,
        <Row title="Complexity" key="complexity">
          <Badge kind={complexityKind(result.complexity.type)}>{result.complexity.summary}</Badge>
        </Row>,
        <Row title="Comparison" key="comparison">
          {comparison.kind === 'same' ? (
            <>
              <Badge kind="success">same</Badge>
              <p>It matches the same as the original on every input, with the same kept captures.</p>
            </>
          ) : comparison.kind === 'unknown' ? (
            <>
              <Badge kind="secondary">unknown</Badge>
              <p>The comparison does not support these regular expressions, or the time ran out before it finished.</p>
            </>
          ) : (
            <>
              <Badge kind="warning">different</Badge>
              <p>They match differently on the input below, the shortest such input. Read it before you replace the original.</p>
              <pre>{formatInput(comparison.input)}</pre>
              <MatchTable kept={result.kept} original={comparison.original} repaired={comparison.repaired} />
            </>
          )}
        </Row>,
      );
      break;
    }
  }
  return <>{rows}</>;
};

type Props = {
  recorded?: boolean;
  /** The repair, or `null` while it runs. */
  snapshot: RepairSnapshot | null;
  log: string[];
  permalink: string | null;
  children?: React.ReactNode;
};

const RepairResult: React.FC<Props> = ({ recorded = false, snapshot, log, permalink, children }) => (
  <ResultCard
    recorded={recorded}
    build={snapshot?.build ?? null}
    time={snapshot?.time ?? 0}
    date={snapshot?.date ?? null}
  >
    {children}
    {recorded && snapshot !== null ? (
      <Row title="Input">
        <pre>{snapshot.input}</pre>
      </Row>
    ) : null}
    {snapshot === null ? <Loading /> : <RepairRows snapshot={snapshot} />}
    {snapshot !== null && permalink !== null ? (
      <Row title="Permalink">
        <Permalink url={permalink} />
      </Row>
    ) : null}
    <LogRow log={log} />
  </ResultCard>
);

export default RepairResult;
