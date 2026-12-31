import React from 'react';
import { useFormContext } from 'react-hook-form';

import NumberInput from '../form/NumberInput';
import Select from '../form/Select';
import TextArea from '../form/TextArea';
import { formatBuild } from './builds';
import styles from './Demo.module.css';
import Field from './Field';
import {
  DEFAULT_DIALECT,
  DIALECT_TITLES,
  USAGE_LABELS,
  byCategory,
  dialectOf,
  dialectsOf,
  isPromoted,
  paramsOf,
  selectValues,
  titleOf,
} from './params';

import type { Build } from './builds';
import type { Mode, Param } from './params';

const ParamInput: React.FC<{ param: Param; dialect: string; disabled?: boolean }> = ({
  param,
  dialect,
  disabled = false,
}) => {
  const { name, defaultValue, type, setting } = param;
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
  return (
    <Select
      id={name}
      name={name}
      values={values}
      {...(setting === 'usage' ? { labels: USAGE_LABELS } : {})}
      defaultValue={byDialect ? values[0]! : String(defaultValue)}
      disabled={disabled}
    />
  );
};

const DemoParams: React.FC<{ build: Build; mode: Mode }> = ({ build, mode }) => {
  const { watch } = useFormContext();
  const dialect = dialectOf({ dialect: watch('dialect') }, build);
  const params = paramsOf(build, dialect, mode).filter((param) => !isPromoted(param));
  return (
    <details>
      <summary>Other parameters</summary>

      {byCategory(params).map(([title, params]) => (
        <section className={styles.paramCategory} key={title}>
          <h4 className={styles.paramCategoryTitle}>{title}</h4>
          {params.map((param) => (
            <div className={styles.param} key={param.name}>
              <h5 className={styles.rowTitle}>
                {`${titleOf(param, dialect)}${param.type === 'duration' ? ' (ms)' : ''}`}
              </h5>
              <ParamInput param={param} dialect={dialect} />
            </div>
          ))}
        </section>
      ))}
    </details>
  );
};

const DemoDialect: React.FC<{ build: Build; mode: Mode; disabled: boolean }> = ({ build, mode, disabled }) => {
  const { watch, setValue } = useFormContext();
  const selected = watch('dialect');
  const dialects = dialectsOf(build);

  // A dialect that the build does not have is replaced with the default one.
  React.useEffect(() => {
    if (selected !== undefined && !dialects.includes(String(selected))) {
      setValue('dialect', DEFAULT_DIALECT);
    }
  }, [selected, dialects.join()]);

  const dialect = dialectOf({ dialect: selected }, build);
  const params = paramsOf(build, dialect, mode);
  const param = params.find(({ name }) => name === 'dialect');
  if (param === undefined) return null;
  return (
    <>
      <Field
        id="dialect"
        title={param.title}
        details={{ to: `/docs/usage/dialects/${dialect}`, name: DIALECT_TITLES[dialect] ?? dialect }}
      >
        <Select
          id="dialect"
          name="dialect"
          values={dialects}
          labels={DIALECT_TITLES}
          defaultValue={String(param.defaultValue)}
          disabled={disabled}
        />
      </Field>
      {params
        .filter(({ setting }) => setting !== null)
        .map((param) => (
          <Field
            key={param.name}
            id={param.name}
            title={titleOf(param, dialect)}
            {...(param.setting === 'usage'
              ? { details: { to: '/docs/usage/dialects#usage-of-the-pattern', name: 'Usage' } }
              : {})}
          >
            <ParamInput param={param} dialect={dialect} disabled={disabled} />
          </Field>
        ))}
    </>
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
  /** The inputs shown after the dialect. */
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
      <h3 className={styles.cardHeading}>RegExp</h3>
    </div>
    <div className={`card__body ${styles.cardBody}`}>
      <TextArea name="input" defaultValue="/^(a|a)*$/" placeholder="/^(a|a)*$/" />

      <div className={styles.fields}>
        <DemoDialect build={build} mode={mode} disabled={running} />
        {children}
      </div>

      <div className={`margin-vert--sm ${styles.actions}`}>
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

      <DemoParams build={build} mode={mode} />
    </div>
  </div>
);

export default DemoInput;
