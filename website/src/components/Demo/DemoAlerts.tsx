import React from 'react';

import { formatBuild, sameBuild } from './builds';

import type { Build } from './builds';

type Props = {
  build: Build;
  /** The build of the permalink, if any. */
  recordedBuild: Build | null;
  error: string | null;
  notice?: string | null;
  /** The label of the button to run. */
  action: string;
};

const DemoAlerts: React.FC<Props> = ({ build, recordedBuild, error, notice = null, action }) => (
  <>
    {build.type === 'head' ? (
      <div className="alert alert--info margin-vert--lg" role="note">
        HEAD is recheck built from commit {build.commit.slice(0, 7)} of the main branch. Its results may change
        between builds, so a permalink records the build that produced them.
      </div>
    ) : null}

    {error !== null ? (
      <div className="alert alert--danger margin-vert--lg" role="alert">
        {error}
      </div>
    ) : null}

    {notice !== null ? (
      <div className="alert alert--warning margin-vert--lg" role="alert">
        {notice}
      </div>
    ) : null}

    {recordedBuild !== null && !sameBuild(recordedBuild, build) ? (
      <div className="alert alert--warning margin-vert--lg" role="alert">
        This permalink was recorded with recheck {formatBuild(recordedBuild)}, but the Playground now runs{' '}
        {formatBuild(build)}. Press {action} to run the same input and parameters again and compare the results.
      </div>
    ) : null}
  </>
);

export default DemoAlerts;
