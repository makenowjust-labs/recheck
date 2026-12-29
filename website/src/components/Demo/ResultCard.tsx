import React from 'react';

import { formatBuild } from './builds';
import styles from './Demo.module.css';

import type { Build } from './builds';

export const Row: React.FC<{ title: string; children?: React.ReactNode }> = ({ title, children }) => (
  <div className="row">
    <div className="col col--3">
      <h4>{title}</h4>
    </div>
    <div className="col col--9">{children}</div>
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
  date: string | null;
  children: React.ReactNode;
};

const ResultCard: React.FC<Props> = ({ recorded, build, date, children }) => (
  <div className="card margin-vert--lg">
    <div className="card__header">
      <h3>
        Result{' '}
        {recorded ? (
          <span className="badge badge--secondary" title="Shown from the permalink">
            recorded
          </span>
        ) : null}
      </h3>
    </div>
    <div className="card__body">
      <div className="container">{children}</div>
    </div>
    {build !== null ? (
      <div className={`card__footer ${styles.demoResultMeta}`}>
        recheck {formatBuild(build)}
        {date !== null ? ` · ${new Date(date).toLocaleString()}` : null}
      </div>
    ) : null}
  </div>
);

export default ResultCard;
