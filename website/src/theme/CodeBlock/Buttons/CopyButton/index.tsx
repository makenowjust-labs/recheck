import { CodeBlockContextProvider, useCodeBlockContext } from '@docusaurus/theme-common/internal';
import CopyButton from '@theme-original/CodeBlock/Buttons/CopyButton';
import React from 'react';

import { commandsOf } from '@site/src/console';

import type { Props } from '@theme/CodeBlock/Buttons/CopyButton';

/** Copies only the commands of a `console` block, and the whole code of the other blocks. */
const CopyButtonWrapper: React.FC<Props> = (props) => {
  const { metadata, wordWrap } = useCodeBlockContext();
  const code = metadata.language === 'console' ? commandsOf(metadata.code) : metadata.code;
  return (
    <CodeBlockContextProvider metadata={{ ...metadata, code }} wordWrap={wordWrap}>
      <CopyButton {...props} />
    </CodeBlockContextProvider>
  );
};

export default CopyButtonWrapper;
