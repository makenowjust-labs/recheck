import Link from '@docusaurus/Link';
import useBaseUrl from '@docusaurus/useBaseUrl';
import useDocusaurusContext from '@docusaurus/useDocusaurusContext';
import Layout from '@theme/Layout';
import ThemedImage from '@theme/ThemedImage';
import clsx from 'clsx';
import React from 'react';

import CaseStudies from '../components/Homepage/CaseStudies';
import Dialects from '../components/Homepage/Dialects';
import Example from '../components/Homepage/Example';
import Features from '../components/Homepage/Features';
import Recheck from '../components/Homepage/Recheck';
import Redos from '../components/Homepage/Redos';
import Usage from '../components/Homepage/Usage';

import styles from './index.module.css';

function HomeHeader() {
  const { siteConfig } = useDocusaurusContext();
  const sources = {
    light: useBaseUrl('/img/logo-light.svg'),
    dark: useBaseUrl('/img/logo-dark.svg'),
  };
  return (
    <header className={clsx('hero', styles.heroBanner)}>
      <div className={clsx('container', styles.heroBannerContainer)}>
        <div>
          <ThemedImage sources={sources} width={160} height={160} alt="recheck logo" />
          <h1 className="hero__title">
            <Recheck />
          </h1>
          <p className={clsx('hero__subtitle', styles.heroBannerTagline)}>{siteConfig.tagline}</p>
          <p>
            A short input can keep a regular expression matching for years and take down your service. <Recheck /> finds
            such regular expressions before attackers do.
          </p>
          <div className={styles.heroBannerButtons}>
            <Link className="button button--lg button--primary" to="/docs/intro">
              Get Started
            </Link>
            <Link className="button button--lg button--outline button--primary" to="/playground">
              Playground
            </Link>
          </div>
        </div>
        <Example />
      </div>
    </header>
  );
}

export default function Home() {
  const { siteConfig } = useDocusaurusContext();
  return (
    <Layout title="" description={`${siteConfig.title}: ${siteConfig.tagline}`}>
      <HomeHeader />
      <main>
        <Redos />
        <CaseStudies />
        <Features />
        <Dialects />
        <Usage />
      </main>
    </Layout>
  );
}
