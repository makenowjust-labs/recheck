import Link from '@docusaurus/Link';
import React from 'react';

import Highlight from '../Highlight';
import { comparisonTable, describeSame, formatInput, keepsRequested } from './comparison';
import { diffOf } from './edits';
import { describeKeep } from './keep';
import { extract } from './params';
import { encode } from './permalink';
import styles from './Playground.module.css';
import ResultCard, { Badge, CopyButton, Loading, LogRow, Permalink, Row } from './ResultCard';

import type { RepairSnapshot, RxSnapshot } from './permalink';

const Comparison: React.FC<{ result: Extract<RxSnapshot, { status: 'repaired' }> }> = ({ result }) => {
  const { comparison } = result;
  const { columns, rows } = comparisonTable(result);
  return (
    <Row title="Comparison" details={{ to: '/docs/repair/rx#comparison', name: 'Comparison' }}>
      {comparison.kind === 'different' ? (
        <>
          <Badge kind="warning">different</Badge>
          <pre>{formatInput(comparison.input)}</pre>
        </>
      ) : comparison.kind === 'unknown' ? (
        <Badge kind="secondary">unknown</Badge>
      ) : (
        <Badge kind={keepsRequested(result) ? 'success' : 'warning'}>{describeSame(result)}</Badge>
      )}
      <table>
        <thead>
          <tr>
            <th />
            {columns.map((column) => (
              <th key={column}>{column}</th>
            ))}
          </tr>
        </thead>
        <tbody>
          {rows.map(({ title, cells }) => (
            <tr key={title}>
              <td>{title}</td>
              {columns.map((column, i) => (
                <td key={column}>{cells[i]}</td>
              ))}
            </tr>
          ))}
        </tbody>
      </table>
    </Row>
  );
};

const complexityKind = (type: string): string =>
  type === 'exponential' ? 'danger' : type === 'polynomial' ? 'warning' : 'success';

const checkUrlOf = ({ build, params }: RepairSnapshot, repaired: string): string =>
  `/playground/#${encode({ v: 1, build, input: repaired, params }, 'input')}`;

const RepairRows: React.FC<{ snapshot: RepairSnapshot }> = ({ snapshot }) => {
  const { input, keep, result } = snapshot;
  const rows = [
    <Row title="Keep" key="keep">
      <p>{describeKeep(keep)}</p>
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
      rows.push(
        <Row title="Status" key="status">
          <Badge kind="success">repaired</Badge>
          {result.isTimeout ? (
            <div className="alert alert--warning margin-bottom--md">
              The time ran out before the repair finished, so this is the best one so far. A longer timeout may give a
              better one, or one that keeps more.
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
        <Row title="Complexity" key="complexity">
          <Badge kind={complexityKind(result.complexity.type)}>{result.complexity.summary}</Badge>
        </Row>,
        <Comparison result={result} key="comparison" />,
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
