import React from 'react';

import PlaygroundPage from '../../components/Playground/PlaygroundPage';
import Repair from '../../components/Playground/Repair';

export default function RepairPlayground() {
  return (
    <PlaygroundPage
      title="Repair Playground"
      description="Repair a regular expression in your browser!"
      label="Repair"
    >
      <Repair />
    </PlaygroundPage>
  );
}
