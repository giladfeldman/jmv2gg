// About section: licence and citation (single-page app, linked from the header as #about).
const VERSION = '0.2.10';
const YEAR = '2026';
const TITLE = 'jmv2gg: Editable Publication Figures from Jamovi Analysis Code';
const REPO = 'https://github.com/giladfeldman/jmv2gg';
const ORCID = 'https://orcid.org/0000-0003-2812-6599';

export const BIBTEX = `@software{feldman_jmv2gg_${YEAR},
  author = {Feldman, Gilad},
  title = {{${TITLE}}},
  year = {${YEAR}},
  version = {${VERSION}},
  url = {${REPO}},
  license = {AGPL-3.0-only}
}`;

export function AboutPage() {
  return <section className="about" id="about">
    <h2>About</h2>
    <section id="cite" data-license-citation>
      <h3>Licence and citation</h3>
      <p>Copyright (C) {YEAR} Gilad Feldman. Licensed under the{' '}
        <a href="https://www.gnu.org/licenses/agpl-3.0.html" target="_blank" rel="noreferrer">GNU Affero General
          Public License v3.0</a> (AGPL-3.0-only).</p>
      <p>You may use, study, modify and share jmv2gg, including commercially, provided that the complete source code
        of any modified version is published under the same licence, also when it is offered as a hosted service.
        Commercial licences without these conditions are available from the author.</p>
      <p>Cite it as (APA): Feldman, G. ({YEAR}). <em>{TITLE}</em> (Version {VERSION}) [Computer software].{' '}
        <a href={REPO} target="_blank" rel="noreferrer">{REPO}</a></p>
      <pre className="about-bibtex">{BIBTEX}</pre>
      <p>Author: Gilad Feldman, <a href={ORCID} target="_blank" rel="noreferrer">ORCID {ORCID.replace('https://orcid.org/', '')}</a>.</p>
    </section>
  </section>;
}
