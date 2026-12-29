import React from 'react';

import Repair from '../../components/Demo/Repair';
import PlaygroundPage from '../../components/PlaygroundPage';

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
