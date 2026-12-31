import React from 'react';
import { useController, useFormContext } from 'react-hook-form';

export type Props = { name: string } & React.InputHTMLAttributes<HTMLInputElement>;

/** Checkbox is an input of a boolean, whose form value is `"true"` or `"false"`. */
const Checkbox: React.FC<Props> = ({ name, ...props }) => {
  const { control } = useFormContext();
  const {
    field: { value, onChange, ...field },
  } = useController({ control, name, defaultValue: 'false' });

  return (
    <input
      type="checkbox"
      {...props}
      {...field}
      checked={value === 'true'}
      onChange={(event) => onChange(String(event.target.checked))}
    />
  );
};

export default Checkbox;
