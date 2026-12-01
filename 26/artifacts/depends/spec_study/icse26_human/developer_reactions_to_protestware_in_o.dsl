paper: developer_reactions_to_protestware_in_o
title: Developer Reactions to Protestware in Open Source Software: The cases of color.js and es5.ext
venue: ICSE 2026 (as catalogued; the PDF read is arXiv:2409.15674v2, 18 Oct 2024, journal-manuscript layout, 27 pages)
name: system Colors — colors.js, npm package turned protestware on 2022-01-08 (infinite loop / LIBERTY output); 578 coded posts. A case, not a system under evaluation (SPECFAIL:NO-SUBJECT)
name: system Es5ext — es5-ext, npm package that prints a "Call for peace" postinstall message on Russian time zones, 2022-03-08; 106 coded posts. A case, not a system (SPECFAIL:NO-SUBJECT)
name: system Protestware — the two protestware cases pooled (colors.js + es5-ext); in RQ2 the 684 coded posts about them. A corpus, not a system (SPECFAIL:NO-SUBJECT)
name: baseline Uaparser — ua-parser-js, npm package hijacked to ship malicious versions (advisory 2021-10-23); security-vulnerability baseline
name: baseline Log4j — Apache log4j, CVE-2021-44228 / Log4Shell (advisory 2021-12-10); security-vulnerability baseline
name: baseline Vulnerability — the two vulnerability baselines pooled (ua-parser + log4j) (SPECFAIL:MULTI-BASELINE)
name: term engagement — RQ1 metric family: developers and posts engaged within 1, 7 or 14 days of the start point (p8 l17-38); not in the SPEC family table
name: term discourse — RQ2 family: shares of the 684 coded posts by stance, communicative style, rights and ethics, dissemination, reputation, mitigation; not in the SPEC family table
name: term abandonment — RQ3 family: dependency changes (none / added / removed / upgraded / downgraded) in repositories that depend on the case package after the disruption; not in the SPEC family table
name: term reliability — inter-coder agreement of the manual coding (Cohen's kappa); not in the SPEC family table
name: term post — any issue, PR or commit comment on GitHub, or a Reddit / Hacker News comment; a comment and its reply are two posts (p7 l11-12, l39-40)
name: term coded — passed the RQ2 filter (links directly to colors.js or es5-ext) and was manually coded by three researchers (p10 l15-16, l32-49)
note: no artifact package was provided; the paper's data DOI 10.5281/zenodo.8207976 (p21 l36-39) was not inspected, so there are no artifact: lines
note: all p/l loci are pages and pdftotext -layout lines of the arXiv manuscript; the camera-ready pagination is not available (SPECFAIL:LOCUS)
note: qualitative case study: the "systems" are two npm packages and a pooled corpus of posts; the paper builds nothing and measures no property of software

explain(engagement)
  explain(engagement(discussion))
    engagement(discussion, Protestware) ? vs Vulnerability @ §1 p3 l24-25 -- "developers comparatively engage in protestware discussions similar to security vulnerabilities"; two cases pooled against two baselines pooled, read off Table 1; the paper states it "cannot make any statistical claims" (§6 p19 l36-37) -- SPECFAIL:NO-SUBJECT
      engagement(discussion, github, Protestware) ? vs Vulnerability @ abstract p1 l28-29 §1 p3 l27-29 §4.1 p8 l39-42 p9 l33-34 -- "spread more quickly on the GitHub platform" during the early stages; direction known, no magnitude, two baselines -- SPECFAIL:MULTI-BASELINE
      engagement(discussion, social-media, Protestware) ? vs Vulnerability @ abstract p1 l29 §1 p3 l29-30 §4.1 p8 l40-42 p9 l34-36 -- slower: "security vulnerabilities tend to spread faster on social media" (Hackernews, Reddit) -- SPECFAIL:MULTI-BASELINE
    explain(engagement(discussion, github))
      developers(discussion, github, days=7, Colors) = 136 devs @ §4.1 table1 p9 l8 p3 l25-26 p8 l42-43 p9 l36-37
      posts(discussion, github, days=7, Colors) = 245 posts @ §4.1 table1 p9 l12 p3 l26 p9 l37
      developers(discussion, github, days=14, Es5ext) = 155 devs @ §4.1 table1 p9 l9 p3 l26-27
      posts(discussion, github, days=14, Es5ext) = 720 posts @ §4.1 table1 p9 l13 p3 l27
      developers(discussion, github, days=7, Uaparser) = 50 devs @ §4.1 table1 p9 l8 p8 l43-44 -- "only 50 developers at the same time"
      developers(discussion, github, days=7, Log4j) = 55 devs @ §4.1 table1 p9 l8
      ! developers(discussion, github, days=1, Colors) = 9 devs @ §4.1 table1 p9 l7 -- below ua-parser (21) and log4j (24) after one day, posts 11 vs 24 and 32 (l11): "faster in the early stages" does not hold on day one
      ! developers(discussion, github, days=7, Es5ext) = 37 devs @ §4.1 table1 p9 l8 -- below both baselines (50, 55) after seven days; es5-ext overtakes them only at fourteen days (155 vs 56)
    explain(engagement(discussion, social-media))
      posts(discussion, social-media, reddit, days=1, Uaparser) = 146 posts @ §4.1 table1 p9 l21 p8 l44 p9 l38-39 -- vs 53 for colors.js the same day
      posts(discussion, social-media, hackernews, days=1, Log4j) = 19 posts @ §4.1 table1 p9 l16 -- vs 7 for colors.js
      posts(discussion, social-media, reddit, days=1, Colors) = 53 posts @ §4.1 table1 p9 l21
      ! posts(discussion, social-media, reddit, days=1, Log4j) = 2 posts @ §4.1 table1 p9 l21 -- below colors.js (53) after one day and after fourteen (51 vs 130): "faster on social media" does not hold for log4j on Reddit
      ! posts(discussion, social-media, hackernews, days=14, Uaparser) = 7 posts @ §4.1 table1 p9 l18 -- below colors.js (12) at fourteen days: does not hold for ua-parser on Hacker News
      posts(discussion, social-media, Es5ext) = 1 post @ §4.1 table1 p9 l23 -- one Reddit post within fourteen days, no Hacker News thread

explain(discourse)
  explain(discourse(protestware))
    themes(protestware, Protestware) = {dissemination, stance, reputation, style, rights-ethics} @ abstract p1 l30-33 §1 p4 l9-10 p4 l29-30 §4.2 fig4 p12 l11 §8 p21 l10-11 -- "taxonomy of protestware discussions", five major themes from a thematic analysis of 684 posts; the paper's stated contribution ("first large-scale exploration into protestware") -- SPECFAIL:INSTRUMENT
    posts(protestware, coded, Protestware) = 684 posts @ abstract p1 l31-32 §4.2 table2 p10 l11 p10 l18-19 -- 578 colors.js + 106 es5-ext after filtering, from 1,640 (1,458 GitHub + 182 social media); the population every RQ2 percentage is a share of -- SPECFAIL:POPULATION
    posts(protestware, stance=none, Protestware) = 68% @ §4.2 p11 l7-8 p11 l28-30 p15 l19 fig3 p12 l6 -- "most developers in the discussions did not express a clear stance" -- SPECFAIL:NO-SUBJECT
    posts(protestware, stance=expressed, Protestware) = 32% @ §4.2 p11 l8 -- SPECFAIL:NO-SUBJECT
      posts(protestware, stance=opposing, Protestware) = 21% @ §4.2 p11 l8-9 p11 l25-27 p15 l20 -- "the majority were opposed to protestware" -- SPECFAIL:CONDITION-RULE
      posts(protestware, stance=favorable, Protestware) = 11% @ §4.2 p11 l20-24 -- SPECFAIL:CONDITION-RULE
    posts(protestware, style=offensive, Protestware) = 9% @ §4.2 p11 l33-36 p11 l10 p15 l21 -- "Offensive/Hate and Toxic" -- SPECFAIL:NO-SUBJECT
    posts(protestware, style=ironic, Protestware) = 19% @ §4.2 p11 l37-41 -- "Ironic/Implicit" -- SPECFAIL:NO-SUBJECT
    posts(protestware, style=direct, Protestware) = 28% @ §4.2 p11 l42-45 p15 l21 -- SPECFAIL:NO-SUBJECT
    posts(protestware, style=none, Protestware) = 44% @ §4.2 p11 l46-48 -- SPECFAIL:NO-SUBJECT
    style(protestware, stance=opposing, Protestware) ∈ {direct, offensive} @ §1 p3 l42-44 §4.2 p11 l4-10 fig3 p12 l6 §5 p18 l26-28 -- co-occurrence: opposing "more frequently associated with direct and offensive/hate and toxic" styles; R5 "many of the opposing stances ... were toxic"; the cell counts exist only in Fig. 3, none is printed in the text -- SPECFAIL:DIRECTION
    style(protestware, stance=favorable, Protestware) ∈ {direct} @ §1 p3 l44 fig3 p12 l6 -- "favorable stances were often expressed with direct styles" -- SPECFAIL:DIRECTION
    pvalue(protestware, chi2, style, stance, Protestware) < 0.001 @ §4.2 p11 l11-16 -- Pearson's chi-squared over communicative style x stance, "highly significant"; no effect size, no cell counts -- SPECFAIL:STATISTICS
    posts(protestware, rights=legal, Protestware) = 8% @ §4.2 p13 l9-11 p15 l23 -- SPECFAIL:NO-SUBJECT
    posts(protestware, rights=moral, Protestware) = 19% @ §4.2 p13 l12-14 p15 l23 -- SPECFAIL:NO-SUBJECT
    posts(protestware, rights=oss-philosophy, Protestware) = 15% @ §4.2 p13 l15-17 p15 l23 -- SPECFAIL:NO-SUBJECT
    posts(protestware, rights=none, Protestware) = 58% @ §4.2 p13 l18-20 fig5 p13 l6 -- SPECFAIL:NO-SUBJECT
    ! posts(protestware, rights=any, Protestware) > 50% @ §5 p17 l39-40 -- "most of the posts discuss rights and ethics" (R1); the RQ2b figures give 58% none, i.e. 42% with any rights-and-ethics content -- SPECFAIL:NO-SUBJECT
    posts(protestware, links=true, Protestware) = 21% @ §4.2 p13 l22-25 p15 l23-24 §5 p18 l38 -- "disseminate and response": the post carries external links about the protestware -- SPECFAIL:NO-SUBJECT
    posts(protestware, links=false, Protestware) = 79% @ §4.2 p13 l26-28 -- SPECFAIL:NO-SUBJECT
    posts(protestware, reputation=maintainer, Protestware) = 21% @ §4.2 p13 l31-33 p15 l24 -- SPECFAIL:NO-SUBJECT
    posts(protestware, reputation=community, Protestware) = 11% @ §4.2 p14 l19-22 -- "OSS Community" -- SPECFAIL:NO-SUBJECT
    posts(protestware, reputation=personal, Protestware) = 13% @ §4.2 p14 l23-26 -- SPECFAIL:NO-SUBJECT
    posts(protestware, reputation=github, Protestware) = 5% @ §4.2 p14 l27-30 -- SPECFAIL:NO-SUBJECT
    posts(protestware, reputation=none, Protestware) = 50% @ §4.2 p14 l31-32 -- SPECFAIL:NO-SUBJECT
    posts(protestware, mitigation=yes, Protestware) = 35% @ §1 p4 l15-16 §4.2 p14 l33-40 table3 p14 l11 -- "technical instructions for mitigating protestware": 239 of 684 (230 colors.js + 9 es5-ext) -- SPECFAIL:NO-SUBJECT
      posts(protestware, mitigation=dependency, Protestware) = 11% @ §1 p4 l17 §4.2 p14 l47-49 p15 l26 table3 p14 l8 -- 77 posts, all colors.js -- SPECFAIL:CONDITION-RULE
      posts(protestware, mitigation=license, Protestware) = 7% @ §1 p4 l17 §4.2 p14 l44-46 p15 l26-27 table3 p14 l9 -- 46 + 1 posts -- SPECFAIL:CONDITION-RULE
      posts(protestware, mitigation=alternative, Protestware) = 3% @ §1 p4 l18 §4.2 p14 l41-43 p15 l27 table3 p14 l10 -- 23 posts, e.g. chalk, kleur, cli-color, colorette -- SPECFAIL:CONDITION-RULE
      posts(protestware, mitigation=other, Protestware) = 13% @ §4.2 p15 l4-8 p15 l27-28 table3 p14 l7 -- 84 + 8 posts -- SPECFAIL:CONDITION-RULE
    posts(protestware, mitigation=none, Protestware) = 65% @ §4.2 p15 l10-12 p15 l28 -- SPECFAIL:NO-SUBJECT
    posts(protestware, mitigation=yes, Colors) = 230 posts @ §4.2 table3 p14 l11 p14 l36-38 -- 34% of the 684 coded posts, 40% of the 578 colors.js posts; "developers are more likely to provide mitigation strategies for colors.js compared to es5-ext"
    posts(protestware, mitigation=yes, Es5ext) = 9 posts @ §4.2 table3 p14 l11 p14 l36-38 -- 1% of the 684 coded posts, 8% of the 106 es5-ext posts

provide(reliability)
  provide(reliability(coding))
    kappa(coding) ∈ [0.67, 0.80] @ §4.2 p10 l35-38 -- three researchers coding 30 posts after a 20-post pilot; agreement called "moderate" (Viera and Garrett 2005) -- SPECFAIL:STATISTICS
      kappa(coding, technical) = 0.73 @ §4.2 p10 l36
      kappa(coding, dissemination) = 0.80 @ §4.2 p10 l36-37
      kappa(coding, stance) = 0.75 @ §4.2 p10 l37
      kappa(coding, reputation) = 0.67 @ §4.2 p10 l37
      kappa(coding, style) = 0.67 @ §4.2 p10 l37-38
      kappa(coding, rights-ethics) = 0.78 @ §4.2 p10 l38
      note: the evidence is three human coders, a code schema and round-table consensus over 139 uncertain posts (p10 l41-49), which the paper itself says independent coders might not replicate (§6 p19 l29-34); no artifact class names a coding sheet or a rater -- SPECFAIL:EVIDENCE-KIND

explain(abandonment)
  explain(abandonment(dependency))
    abandonment(dependency, Protestware) ? vs Vulnerability @ §1 p4 l24-25 §4.3 p16 l37 p17 l14-15 §8 p21 l11-12 -- "developers are less likely to abandon the protestware" when compared to vulnerabilities; R2 (§5 p17 l44-46) cites RQ1 for this, it is RQ3 -- SPECFAIL:MULTI-BASELINE
    repos(dependency, Colors) = 146 repos @ §4.3 table4 p16 l11 p16 l39-42 p17 l16 -- JavaScript repositories from backtrack stage 1 (4,961) whose package.json lists colors.js; "greater than the vulnerability baseline, ua-parser" (18) -- SPECFAIL:POPULATION
      ! repos(dependency, change=removed, Colors) = 15% @ §4.3 table4 p16 l20 p16 l45-47 p17 l16-17 §5 p17 l45-46 p18 l46-47 -- "only 15% abandoned"; this is higher than the 6% of ua-parser and log4j (p17 l17-18), so "less likely to abandon" holds only if abandoning means any dependency change (77% no change vs 6% and 3%)
      repos(dependency, change=none, Colors) = 77% @ §4.3 table4 p16 l18
      repos(dependency, change=upgraded, Colors) = 7% @ §4.3 table4 p16 l21
      repos(dependency, change=added, Colors) = 0.5% @ §4.3 table4 p16 l19
      repos(dependency, change=downgraded, Colors) = 0.5% @ §4.3 table4 p16 l22
    repos(dependency, Es5ext) = 1 repo @ §4.3 table4 p16 l11 p15 l41-45 -- the es5-ext repository itself; stage-one backtracking found no other repository
      repos(dependency, change=none, Es5ext) = 100% @ §4.3 table4 p16 l18
    repos(dependency, Uaparser) = 18 repos @ §4.3 table4 p16 l11 p16 l41-42
      repos(dependency, change=removed, Uaparser) = 6% @ §4.3 table4 p16 l20 p16 l47-48
      repos(dependency, change=upgraded, Uaparser) = 82% @ §4.3 table4 p16 l21 p17 l7-9 -- "addressed the vulnerability by upgrading"
      repos(dependency, change=none, Uaparser) = 6% @ §4.3 table4 p16 l18
    repos(dependency, Log4j) = 29 repos @ §4.3 table4 p16 l11 -- Java projects via the GraphQL dependency list (p16 l31-35)
      repos(dependency, change=removed, Log4j) = 6% @ §4.3 table4 p16 l20 p16 l47-48
      repos(dependency, change=upgraded, Log4j) = 54% @ §4.3 table4 p16 l21 p17 l7-9
      repos(dependency, change=none, Log4j) = 3% @ §4.3 table4 p16 l18

explain(popularity)
  explain(popularity(dependents))
    popularity(dependents, Colors) ? vs Uaparser @ §4.3 p16 l42-44 -- "compared to the ua-parser, ... the repositories affected by the protestware are relatively popular"; the medians quoted as evidence are below ua-parser's for commits and stars
      ! commits(dependents, Colors) = 604 median @ §4.3 table4 p16 l14 p16 l43-44 -- ua-parser median 1,974 (max 35,552 vs 35,627)
      ! stars(dependents, Colors) = 124 median @ §4.3 table4 p16 l15 p16 l43-44 -- ua-parser median 445 (max 108,008 vs 25,489)
      contributors(dependents, Colors) = 23 median @ §4.3 table4 p16 l16 p16 l43-44 -- ua-parser median 22
      forks(dependents, Colors) = 46 median @ §4.3 table4 p16 l13 -- ua-parser median 142
