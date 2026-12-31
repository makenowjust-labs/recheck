import React from 'react';

import Highlight from '../Highlight';
import styles from './Hotspot.module.css';

import type { Hotspot as HotspotSpot } from 'recheck';

const CLASS_NAMES = { hot: styles.hotspotHot, warm: styles.hotspotWarm, cold: styles.hotspotCold };

/** Shows the source of a pattern with its hotspot highlighted. */
const Hotspot: React.FC<{ source: string; hotspot: readonly HotspotSpot[] }> = ({ source, hotspot }) => (
  <Highlight
    source={source}
    parts={hotspot.map(({ start, end, temperature }) => ({ start, end, className: CLASS_NAMES[temperature] }))}
  />
);

export default Hotspot;
