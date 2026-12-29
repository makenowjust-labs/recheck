import Link from '@docusaurus/Link';
import React from 'react';
import { useFormContext } from 'react-hook-form';

import NumberInput from '../form/NumberInput';
import Select from '../form/Select';
import TextArea from '../form/TextArea';
import { formatBuild } from './builds';
import styles from './Demo.module.css';
import { DEFAULT_DIALECT, DIALECT_TITLES, dialectOf, dialectsOf, paramsOf, selectValues, titleOf } from './params';

import type { Build } from './builds';
import type { Mode, Param } from './params';

const ParamInput: React.FC<{ param: Param; dialect: string }> = ({ param, dialect }) => {
  const { name, defaultValue, type } = param;
  const { getValues, setValue } = useFormContext();
  const values = selectValues(param, dialect);
  const byDialect = typeof type === 'object' && 'selectByDialect' in type;

  // A value of another dialect or build is replaced with the default of this one.
  React.useEffect(() => {
    if (byDialect && !values.includes(String(getValues(name)))) {
      setValue(name, values[0]);
    }
  }, [byDialect, values.join()]);

  if (type === 'duration') {
    return <NumberInput name={name} defaultValue={defaultValue} step={100} />;
  }
  if (type === 'float') {
    return <NumberInput name={name} defaultValue={defaultValue} step={0.001} />;
  }
  if (type === 'integer') {
    return <NumberInput name={name} defaultValue={defaultValue} step={1} />;
  }
  return <Select name={name} values={values} defaultValue={byDialect ? values[0]! : String(defaultValue)} />;
};

const DemoParams: React.FC<{ build: Build; mode: Mode }> = ({ build, mode }) => {
  const { watch } = useFormContext();
  const dialect = dialectOf({ dialect: watch('dialect') }, build);
  return (
    <details>
      <summary>Parameters</summary>

      <div className="container">
        {paramsOf(build, dialect, mode)
          .filter(({ name }) => name !== 'dialect')
          .map((param) => (
            <div className="row margin-vert--sm" key={param.name}>
              <div className="col col--3">
                <h4>{`${titleOf(param, dialect)}${param.type === 'duration' ? ' (ms)' : ''}`}</h4>
              </div>
              <div className="col col--2 col--offset-1">
                <ParamInput param={param} dialect={dialect} />
              </div>
            </div>
          ))}
      </div>
    </details>
  );
};

const DemoDialect: React.FC<{ build: Build; disabled: boolean }> = ({ build, disabled }) => {
  const { watch, setValue } = useFormContext();
  const selected = watch('dialect');
  const dialects = dialectsOf(build);

  // A dialect that the build does not have is replaced with the default one.
  React.useEffect(() => {
    if (selected !== undefined && !dialects.includes(String(selected))) {
      setValue('dialect', DEFAULT_DIALECT);
    }
  }, [selected, dialects.join()]);

  const param = paramsOf(build).find(({ name }) => name === 'dialect');
  if (param === undefined) return null;
  const dialect = dialectOf({ dialect: selected }, build);
  return (
    <div className={`margin-top--sm ${styles.dialect}`}>
      <label htmlFor="dialect">{param.title}</label>
      <div className={styles.dialectSelect}>
        <Select
          id="dialect"
          name="dialect"
          values={dialects}
          labels={DIALECT_TITLES}
          defaultValue={String(param.defaultValue)}
          disabled={disabled}
        />
      </div>
      <Link
        className={styles.dialectDetails}
        to={`/docs/usage/dialects/${dialect}`}
        aria-label={`Details of ${DIALECT_TITLES[dialect] ?? dialect}`}
        title={`Details of ${DIALECT_TITLES[dialect] ?? dialect}`}
        target="_blank"
        rel="noopener noreferrer"
      >
        <svg viewBox="0 0 24 24" width="20" height="20" aria-hidden="true">
          <g fill="none" stroke="currentColor" strokeWidth="2" strokeLinecap="round">
            <circle cx="12" cy="12" r="9" />
            <path d="M12 11v6M12 7.5v.01" />
          </g>
        </svg>
      </Link>
    </div>
  );
};

const LOCAL_NOTE = 'Everything runs in your browser. The regular expression and the results are never sent to a server.';

const LocalNote: React.FC = () => {
  const [open, setOpen] = React.useState(false);
  return (
    <div className={styles.localNote}>
      <span className={styles.localNoteText}>{LOCAL_NOTE}</span>
      <button
        type="button"
        className={styles.localNoteIcon}
        aria-label={LOCAL_NOTE}
        aria-expanded={open}
        onClick={() => setOpen((open) => !open)}
      >
        i
      </button>
      {open ? (
        <div className={styles.localNotePopover} role="tooltip">
          {LOCAL_NOTE}
        </div>
      ) : null}
    </div>
  );
};

type Props = {
  mode: Mode;
  /** The label of the button to run. */
  action: string;
  run: () => void;
  cancel: () => void;
  running: boolean;
  builds: Build[];
  build: Build;
  defaultBuild: Build;
  /** The inputs shown under the dialect. */
  children?: React.ReactNode;
};

const DemoInput: React.FC<Props> = ({
  mode,
  action,
  run,
  cancel,
  running,
  builds,
  build,
  defaultBuild,
  children,
}) => (
  <div className="card margin-vert--lg">
    <div className="card__header">
      <h3>RegExp</h3>
    </div>
    <div className="card__body">
      <div className="container">
        <div className="row row--no-gutters margin-top-sm">
          <div className="col col--12">
            <TextArea name="input" defaultValue="/^(a|a)*$/" placeholder="/^(a|a)*$/" />
          </div>
        </div>

        <DemoDialect build={build} disabled={running} />
        {children}

        <div className={`margin-top--sm ${styles.actions}`}>
          <LocalNote />
          <div className={styles.version}>
            <Select
              name="version"
              values={builds.map(formatBuild)}
              defaultValue={formatBuild(defaultBuild)}
              aria-label="recheck version"
              disabled={running}
            />
          </div>
          <div>
            {running ? (
              <button className="button button--secondary" onClick={() => cancel()}>
                Cancel
              </button>
            ) : null}
            <button className="button button--primary" onClick={() => run()} disabled={running}>
              {action}
            </button>
          </div>
        </div>

        <div className="row margin-top--sm row--no-gutters">
          <div className="col col--12">
            <DemoParams build={build} mode={mode} />
          </div>
        </div>
      </div>
    </div>
  </div>
);

export default DemoInput;
