import Link from '@docusaurus/Link';
import React from 'react';

import Hotspot from '../Hotspot';

import { describeRuntimeAttack, hotspotOf } from './permalink';
import styles from './Playground.module.css';
import ResultCard, { Badge, Loading, LogRow, Permalink, Row } from './ResultCard';

import type { Build } from './builds';
import type { DiagnosticsSnapshot, RefutedAttackSnapshot, UpperBoundSnapshot, WarningSnapshot } from './permalink';

const REPORTS_URL = 'https://github.com/makenowjust-labs/recheck/discussions/categories/reports';
const REPORTS_EMAIL = 'make.just.on@gmail.com';
const SPONSORS_URL = 'https://github.com/sponsors/makenowjust';

// The upper bound that the fuzz checker finds before fuzzing, with its hotspot unless it is linear.
const UpperBoundRow: React.FC<{ source: string; upperBound: UpperBoundSnapshot }> = ({ source, upperBound }) => (
  <Row title="Upper Bound">
    <Badge kind={upperBound.complexity.type === 'linear' ? 'secondary' : 'warning'}>
      {upperBound.complexity.summary}
    </Badge>
    {upperBound.hotspot.length > 0 ? <Hotspot source={source} hotspot={hotspotOf(upperBound)} /> : null}
  </Row>
);

// The attacks that the runtime-attack verification refuted before the result, in the order of the checking.
const RefutedAttacksRow: React.FC<{ refutedAttacks: RefutedAttackSnapshot[] }> = ({ refutedAttacks }) => (
  <Row title="Refuted Attacks">
    {refutedAttacks.map(({ complexity, attackPattern, runtimeAttack }, index) => (
      <div className={styles.resultValue} key={index}>
        <Badge kind="secondary">{complexity}</Badge>
        <pre>
          <code>{attackPattern}</code>
        </pre>
        <p>{describeRuntimeAttack(runtimeAttack)}</p>
      </div>
    ))}
  </Row>
);

/** The alert of what the checking could not do, with the titles that the CLI shows. */
const Warnings: React.FC<{ warnings: WarningSnapshot[] }> = ({ warnings }) => (
  <div className="alert alert--warning margin-bottom--md">
    {warnings.map(({ kind, message }, index) => (
      <p className="margin-bottom--sm" key={index}>
        <strong>{kind.replaceAll('-', ' ')}</strong>: {message}
      </p>
    ))}
    <Link to="/docs/diagnostics#warnings">What the warnings mean</Link>
  </div>
);

/** The rows of what the diagnostics tell. */
export const DiagnosticsRows: React.FC<{
  result: DiagnosticsSnapshot;
  /** The URL to repair the input, which is shown for a vulnerable result. */
  repairUrl: string | null;
}> = ({ result, repairUrl }) => {
  const rows = [];
  switch (result.status) {
    case 'invalid':
      rows.push(
        <Row title="Status" key="status">
          <Badge kind="secondary">invalid</Badge>
        </Row>,
      );
      break;
    case 'unknown':
      rows.push(
        <Row title="Status" key="status">
          <Badge kind="secondary">unknown</Badge>
        </Row>,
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
      if (result.checker) {
        rows.push(
          <Row title="Checker" key="checker">
            <Badge kind="secondary">{result.checker}</Badge>
          </Row>,
        );
      }
      break;
    case 'safe':
      rows.push(
        <Row title="Status" key="status">
          <Badge kind="info">safe</Badge>
        </Row>,
        <Row title="Checker" key="checker">
          <Badge kind="secondary">{result.checker}</Badge>
        </Row>,
      );
      break;
    case 'vulnerable':
      rows.push(
        <Row title="Status" key="status">
          <Badge kind="danger">vulnerable</Badge>
        </Row>,
        <Row title="Complexity" key="complexity">
          <Badge kind={result.complexity.type === 'exponential' ? 'danger' : 'warning'}>
            {result.complexity.summary}
          </Badge>
        </Row>,
        <Row title="Attack String" key="attack">
          <pre>
            <code>{result.attackPattern}</code>
          </pre>
        </Row>,
        <Row title="Hotspot" key="hotspot">
          <Hotspot source={result.source} hotspot={hotspotOf(result)} />
        </Row>,
        <Row title="Checker" key="checker">
          <Badge kind="secondary">{result.checker}</Badge>
        </Row>,
      );
      if (result.runtimeAttack !== undefined) {
        rows.push(
          <Row title="Runtime Attack" key="runtime-attack">
            <p>{describeRuntimeAttack(result.runtimeAttack)}</p>
          </Row>,
        );
      }
      if (repairUrl !== null) {
        rows.push(
          <Row title="Repair" key="repair">
            <p>
              <Link className="button button--sm button--secondary" to={repairUrl}>
                Repair it
              </Link>
            </p>
          </Row>,
        );
      }
      break;
  }
  if (result.status !== 'invalid' && result.upperBound !== undefined) {
    rows.push(<UpperBoundRow source={result.source} upperBound={result.upperBound} key="upper-bound" />);
  }
  if (result.status !== 'invalid' && result.refutedAttacks !== undefined) {
    rows.push(<RefutedAttacksRow refutedAttacks={result.refutedAttacks} key="refuted-attacks" />);
  }
  return <>{rows}</>;
};

const PermalinkRow: React.FC<{ url: string; hasNote: boolean }> = ({ url, hasNote }) => (
  <Row title="Permalink">
    <Permalink url={url} />
    {hasNote ? (
      <div className="alert alert--info margin-top--sm margin-bottom--md" role="note">
        <p>
          This permalink records the result and the parameters, so you can cite it in a vulnerability report. Once the
          vulnerability is fixed and disclosed, please let us know in <a href={REPORTS_URL}>Reports</a> or by email to{' '}
          <a href={`mailto:${REPORTS_EMAIL}`}>{REPORTS_EMAIL}</a>. We list projects using recheck and vulnerabilities
          found with it in <Link to="/docs/case-studies">Case Studies</Link>.
        </p>
        <p className="margin-bottom--none">
          If recheck helped you, consider supporting it on <a href={SPONSORS_URL}>GitHub Sponsors</a>.
        </p>
      </div>
    ) : null}
  </Row>
);

type Props = {
  recorded?: boolean;
  result: DiagnosticsSnapshot | null;
  time: number;
  log: string[];
  build: Build;
  date: string | null;
  permalink: string | null;
  /** The URL to repair the input, which is shown for a vulnerable result. */
  repairUrl: string | null;
  children?: React.ReactNode;
};

const CheckResult: React.FC<Props> = ({
  recorded = false,
  result,
  time,
  log,
  build,
  date,
  permalink,
  repairUrl,
  children,
}) => (
  <ResultCard recorded={recorded} build={result === null ? null : build} time={time} date={date}>
    {children}
    {result === null ? (
      <Loading />
    ) : (
      <>
        {result.status !== 'invalid' && result.warnings !== undefined ? <Warnings warnings={result.warnings} /> : null}
        {recorded ? (
          <Row title="Input">
            <pre>{result.status === 'invalid' ? result.input : `/${result.source}/${result.flags}`}</pre>
          </Row>
        ) : null}
        <DiagnosticsRows result={result} repairUrl={repairUrl} />
        {permalink !== null ? (
          <PermalinkRow url={permalink} hasNote={!recorded && result.status === 'vulnerable'} />
        ) : null}
      </>
    )}
    <LogRow log={log} />
  </ResultCard>
);

export default CheckResult;
