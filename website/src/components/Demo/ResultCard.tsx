import React from 'react';

import { formatBuild } from './builds';
import styles from './Demo.module.css';
import { DetailsLink } from './Field';

import type { Build } from './builds';

type RowProps = {
  title: string;
  /** The page on the row, whose name is for the screen readers. */
  details?: { to: string; name: string };
  children?: React.ReactNode;
};

export const Row: React.FC<RowProps> = ({ title, details, children }) => (
  <div className={styles.resultRow}>
    <h4 className={styles.rowTitle}>
      {title}
      {details === undefined ? null : <DetailsLink {...details} />}
    </h4>
    <div className={styles.resultValue}>{children}</div>
  </div>
);

export const Badge: React.FC<{ kind: string; children: string }> = ({ kind, children }) => (
  <p>
    <span className={`badge badge--${kind}`}>{children}</span>
  </p>
);

export const CopyButton: React.FC<{ text: string }> = ({ text }) => {
  const [copied, setCopied] = React.useState(false);
  const copy = async () => {
    await navigator.clipboard.writeText(text);
    setCopied(true);
    setTimeout(() => setCopied(false), 1500);
  };
  return (
    <button className="button button--sm button--secondary" onClick={copy}>
      {copied ? 'Copied' : 'Copy'}
    </button>
  );
};

export const Loading: React.FC = () => (
  <div className="row">
    <div className="col col--12 text--center">
      <div className={styles.demoResultLoading} role="status" aria-label="Loading">
        <span />
        <span />
        <span />
        <span />
      </div>
    </div>
  </div>
);

export const Permalink: React.FC<{ url: string }> = ({ url }) => (
  <p>
    <a href={url}>{url.length > 80 ? `${url.slice(0, 80)}…` : url}</a> <CopyButton text={url} />
  </p>
);

/** The log of a run, which follows its last message, or nothing without a message. */
export const LogRow: React.FC<{ log: string[] }> = ({ log }) => {
  const bottomRef = React.useRef<HTMLDivElement>(null);
  React.useEffect(() => {
    bottomRef.current?.scrollIntoView({ behavior: 'smooth', block: 'nearest', inline: 'start' });
  }, [log]);

  return log.length > 0 ? (
    <Row title="Log">
      <pre className={styles.demoResultLog}>
        {log.join('\n')}
        <div ref={bottomRef} />
      </pre>
    </Row>
  ) : null;
};

type Props = {
  recorded: boolean;
  /** The build that produced the result, or `null` while it runs. */
  build: Build | null;
  /** The time of the run in milliseconds. */
  time: number;
  date: string | null;
  children: React.ReactNode;
};

const ResultCard: React.FC<Props> = ({ recorded, build, time, date, children }) => (
  <div className="card margin-vert--lg">
    <div className="card__header">
      <h3 className={styles.cardHeading}>
        Result{' '}
        {recorded ? (
          <span className="badge badge--secondary" title="Shown from the permalink">
            recorded
          </span>
        ) : null}
      </h3>
    </div>
    <div className={`card__body ${styles.cardBody}`}>{children}</div>
    {build !== null ? (
      <div className={`card__footer ${styles.demoResultMeta}`}>
        recheck {formatBuild(build)} · {(time / 1000).toFixed(2)} s
        {date !== null ? ` · ${new Date(date).toLocaleString()}` : null}
      </div>
    ) : null}
  </div>
);

export default ResultCard;
