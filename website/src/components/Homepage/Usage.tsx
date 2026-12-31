import Link from '@docusaurus/Link';
import useDocusaurusContext from '@docusaurus/useDocusaurusContext';
import CodeBlock from '@theme/CodeBlock';
import TabItem from '@theme/TabItem';
import Tabs from '@theme/Tabs';
import React from 'react';

import styles from './Homepage.module.css';
import PageLink from './PageLink';
import Recheck from './Recheck';

const JAVASCRIPT = `import { check } from "recheck";

const diagnostics = await check("^(\\\\w+\\\\s?)+$", "");
if (diagnostics.status === "vulnerable") {
  console.log(diagnostics.complexity.summary); // => exponential
  console.log(diagnostics.attack.pattern); // => '0' + '0'.repeat(31) + 'あ'
}`;

const SCALA = `import codes.quine.labs.recheck.ReDoS

ReDoS.check("^(\\\\w+\\\\s?)+$", "")`;

const RUST = `use recheck::{Diagnostics, Parameters, check};

let json = check(r"^(\\w+\\s?)+$", "", &Parameters::default())?;
if let Diagnostics::Vulnerable(vulnerable) = json.parse()? {
    println!("{}", vulnerable.complexity.summary); // => exponential
    println!("{}", vulnerable.attack.pattern); // => '0' + '0'.repeat(31) + 'あ'
}`;

const ESLINT_CONFIG = `import { defineConfig } from "eslint/config";
import redosPlugin from "eslint-plugin-redos";

export default defineConfig([redosPlugin.configs.flat.recommended]);`;

const CLI = `$ recheck '/^(\\w+\\s?)+$/'
$ recheck --dialect=python --runtime-attack '/^(\\w+\\s?)+$/'`;

const Usage: React.FC = () => {
  const { siteConfig } = useDocusaurusContext();
  const sbt = `libraryDependencies += "codes.quine.labs" %% "recheck" % "${siteConfig.customFields?.latestVersion}"`;

  return (
    <section className={styles.section}>
      <div className="container">
        <h2>How to use recheck</h2>
        <p>
          Try <Recheck /> in your browser on the <Link to="/playground">Playground</Link>, or install it for your
          language or tool.
        </p>
        <Tabs>
          <TabItem value="cli" label="CLI">
            <CodeBlock language="console">$ brew install makenowjust-labs/recheck/recheck</CodeBlock>
            <CodeBlock language="console">{CLI}</CodeBlock>
            <PageLink to="/docs/usage/as-cli">As CLI</PageLink>
          </TabItem>
          <TabItem value="scala" label="Scala">
            <CodeBlock language="scala" title="build.sbt">
              {sbt}
            </CodeBlock>
            <CodeBlock language="scala">{SCALA}</CodeBlock>
            <PageLink to="/docs/usage/as-scala-library">As Scala Library</PageLink>
          </TabItem>
          <TabItem value="javascript" label="JavaScript">
            <CodeBlock language="console">$ npm install recheck</CodeBlock>
            <CodeBlock language="tsx">{JAVASCRIPT}</CodeBlock>
            <PageLink to="/docs/usage/as-javascript-library">As JavaScript Library</PageLink>
          </TabItem>
          <TabItem value="rust" label="Rust">
            <CodeBlock language="console">$ cargo add recheck</CodeBlock>
            <CodeBlock language="rust">{RUST}</CodeBlock>
            <PageLink to="/docs/usage/as-rust-library">As Rust Library</PageLink>
          </TabItem>
          <TabItem value="eslint" label="ESLint">
            <CodeBlock language="console">$ npm install --save-dev eslint eslint-plugin-redos</CodeBlock>
            <CodeBlock language="js" title="eslint.config.js">
              {ESLINT_CONFIG}
            </CodeBlock>
            <PageLink to="/docs/usage/as-eslint-plugin">As ESLint Plugin</PageLink>
          </TabItem>
        </Tabs>
      </div>
    </section>
  );
};

export default Usage;
