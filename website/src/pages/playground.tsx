import React from 'react';

import Demo from '../components/Demo';
import PlaygroundPage from '../components/PlaygroundPage';

export default function Playground() {
  return (
    <PlaygroundPage title="Playground" description="Try recheck in your browser!" label="Check">
      <Demo />
    </PlaygroundPage>
  );
}
