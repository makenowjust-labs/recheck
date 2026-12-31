import React from 'react';

import NumberInput from '../form/NumberInput';
import Field from './Field';
import { paramsOf } from './params';

import type { Build } from './builds';
import type { Mode } from './params';

/** Timeout is the input of the time limit of what the page runs. */
const Timeout: React.FC<{ build: Build; mode: Mode; running: boolean }> = ({ build, mode, running }) => {
  const name = mode === 'check' ? 'timeout' : 'repairTimeout';
  const param = paramsOf(build, undefined, mode).find((param) => param.name === name);
  if (param === undefined) return null;
  return (
    <Field
      id={name}
      title="Timeout (ms)"
      details={{ to: `/docs/usage/parameters#${name.toLowerCase()}`, name: param.title }}
    >
      <NumberInput id={name} name={name} defaultValue={param.defaultValue} step={100} disabled={running} />
    </Field>
  );
};

export default Timeout;
