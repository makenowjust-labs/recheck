import React from 'react';

import Check from '../components/Playground/Check';
import PlaygroundPage from '../components/Playground/PlaygroundPage';

export default function Playground() {
  return (
    <PlaygroundPage title="Playground" description="Check a regular expression in your browser!" label="Check">
      <Check />
    </PlaygroundPage>
  );
}
