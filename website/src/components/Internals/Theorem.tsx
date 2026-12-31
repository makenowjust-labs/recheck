import useBrokenLinks from '@docusaurus/useBrokenLinks';
import clsx from 'clsx';
import React from 'react';

import styles from './Theorem.module.css';

interface StatementProps {
  number: number;
  title?: React.ReactNode;
  children: React.ReactNode;
}

const Statement: React.FC<StatementProps & { kind: string; className: string }> = ({
  kind,
  className,
  number,
  title,
  children,
}) => {
  const id = `${kind.toLowerCase()}-${number}`;
  useBrokenLinks().collectAnchor(id);

  return (
    <div id={id} className={clsx(styles.statement, className)}>
      <p className={styles.heading}>
        <strong>
          {kind} {number}
        </strong>
        {title && <> ({title})</>}
      </p>
      {children}
    </div>
  );
};

/** A definition, which `#definition-<number>` links to. */
export const Definition: React.FC<StatementProps> = props => (
  <Statement kind="Definition" className={styles.definition} {...props} />
);

/** A theorem, which `#theorem-<number>` links to. */
export const Theorem: React.FC<StatementProps> = props => (
  <Statement kind="Theorem" className={styles.theorem} {...props} />
);

/** A proof, whose last child must be a paragraph for the mark of the end. */
export const Proof: React.FC<{ title?: string; children: React.ReactNode }> = ({ title = 'Proof', children }) => (
  <div className={styles.proof}>
    <p className={clsx(styles.heading, styles.proofHeading)}>{title}</p>
    {children}
  </div>
);
