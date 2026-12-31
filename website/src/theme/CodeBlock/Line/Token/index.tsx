import Token from '@theme-original/CodeBlock/Line/Token';
import React from 'react';

import type { Props } from '@theme/CodeBlock/Line/Token';

/** Leaves out the escape sequences, whose colors the styles of the tokens show. */
const TokenWrapper: React.FC<Props> = (props) =>
  props.token.types.includes('ansi-escape') ? null : <Token {...props} />;

export default TokenWrapper;
