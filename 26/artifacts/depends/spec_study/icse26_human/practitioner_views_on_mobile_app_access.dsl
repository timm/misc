paper: practitioner_views_on_mobile_app_access
title: Practitioner Views on Mobile App Accessibility: Practices and Challenges
venue: ICSE 2026
name: term developers — the 110 mobile app developers whose survey responses were complete (163 received), 43 countries, recruited on LinkedIn
name: term nonadopters — the 10 respondents who never implemented accessibility features for mobile apps (survey Q13)
name: term guidelines — accessibility guidelines and standards: Android, Apple iOS, WCAG, W3C Mobile, government, BBC (survey Q12)
name: term sdlc — the software development life cycle phase at which respondents test accessibility (free-text Q19)
name: term techniques — the accessibility testing techniques respondents select (Q20, multi-choice)
name: term themes — categories from thematic analysis of free-text answers; two coders, negotiated agreement, no inter-rater statistic
name: term ios — respondents who distribute on the Apple App Store, 75 ("iOS developers")
name: term android — respondents who distribute on Google Play, 77 ("Android developers")
name: term junior — ≤2 years of mobile development experience, 15 respondents
name: term mid — 3-5 years, 47 respondents
name: term senior — ≥6 years, 48 respondents
note: no artifact package was provided to this study; the paper's questionnaire and dataset are cited as [2] (Zenodo 10.5281/zenodo.18238885) and were not inspected
note: page and line numbers are those of arXiv 2601.14131v1 (p1-p13, pdftotext -layout per page); the camera-ready ICSE pagination is unknown
note: the Results section §3 has unnumbered RQ subsections, so RQ findings are located as §3 plus page and line
note: most percentages in the paper are shares of multi-choice selections, not of the 110 respondents (e.g. Android guidelines 66/188 = 35.11%, but 66/110 = 60%); the tree keeps the paper's numbers and says so in glosses

explain(usability) -- SPECFAIL:NO-MEASURE accessibility practice is the property studied; no family fits, usability is the nearest
  explain(usability(accessibility, mobile)) @ abstract p1 l17-22 -- how practitioners approach accessibility in mobile apps and how platform ecosystem and developer experience shape it -- SPECFAIL:NO-VERB the paper characterises, it does not improve or explain a dependency -- SPECFAIL:LOCUS page and line numbers are arXiv 2601.14131v1, the camera-ready pagination is unknown
    participants(accessibility, mobile, survey, developers) = 110 developers @ abstract p1 l19-21 §3 p4 l46-58 -- mixed-methods online survey, 24 questions; 163 responses, 110 complete; 43 countries; 900 LinkedIn connection requests, 720 accepted, invitations sent to those 720 -- SPECFAIL:POPULATION
      note: demographics p4 l13-19: 86.36% male, Asia 35.45%, Africa 25.45%, Europe 17.27%, North America 16.36%; 87.27% full-time; 42.73% with 3-5 years and 34.55% with 6-10 years of mobile experience
    agreement(accessibility, mobile, themes, coders) ? @ §2.5 p4 l21-29 -- two researchers coded free-text answers independently and resolved differences by discussion; no inter-rater reliability computed ("negotiated agreement"); data "not enough to claim theoretical saturation" p4 l35-36 -- SPECFAIL:EVIDENCE-KIND
    explain(importance(accessibility, mobile)) @ §1.1 p2 l28-32 -- RQ1: how developers perceive the importance of accessibility (survey Q11, Likert)
      importance(accessibility, mobile, developers) = important @ §3 p5 l74-75 -- RQ1 summary: "developers generally perceive accessibility as important"; abstract p1 l22-23 -- SPECFAIL:NO-NUMBER
        importance(accessibility, mobile, developers, rating=very) = 49.09% @ §3 p5 l20-22 -- 54 of 110
        importance(accessibility, mobile, developers, rating=moderately) = 28.18% @ §3 p5 l22-23 -- 31 of 110
        importance(accessibility, mobile, developers, rating=extremely) = 15.45% @ §3 p5 l23 -- 17 of 110
        importance(accessibility, mobile, developers, rating=slightly) = 7.27% @ §3 p5 l25 -- 8 of 110
        importance(accessibility, mobile, developers, rating=moderately-or-above) ≈ 93% @ §5 p10 l24-25 -- "nearly 93% view accessibility as moderately important"; 49.09 + 28.18 + 15.45 = 92.72%
      gap(accessibility, mobile, developers, perception, practice) ? @ §5 p10 l24-38 §4.3 p10 l40-42 -- "the platform-practice gap": high perceived importance but narrow, text-focused implementation and little awareness of platform-independent standards; §4.3 says the study "quantifies" the gap but no gap number is given -- SPECFAIL:NO-NUMBER
    explain(familiarity(accessibility, mobile, guidelines)) @ §1.1 p2 l28-32 -- RQ1: which accessibility guidelines developers are familiar with (survey Q12, multi-choice)
      familiarity(accessibility, mobile, guidelines, developers) = limited @ §3 p5 l75-80 -- RQ1 summary: familiarity is limited, mostly platform-specific guidelines; 45 participants chose several, 1.71 selections per participant (p5 l27-29) -- SPECFAIL:NO-NUMBER
        familiarity(accessibility, mobile, guidelines, developers, guideline=android) = 35.11% @ §3 p5 l30-31 -- 66 participants; share of 188 selections (66/110 = 60% of respondents)
        familiarity(accessibility, mobile, guidelines, developers, guideline=apple) = 32.98% @ §3 p5 l31-32 -- 62 participants
        familiarity(accessibility, mobile, guidelines, developers, guideline=wcag) = 10.11% @ §3 p5 l33-34 -- 19 participants; the only universal standard widely named
        familiarity(accessibility, mobile, guidelines, developers, guideline=w3c-mobile) = 7.98% @ §3 p5 l34-35 -- 15 participants
        familiarity(accessibility, mobile, guidelines, developers, guideline=government) = 4.79% @ §3 p5 l36 -- 9 participants; 1 named the BBC guidelines
        familiarity(accessibility, mobile, guidelines, developers, guideline=none) = 8.51% @ §3 p5 l40-41 -- 16 participants unfamiliar with any guideline
        familiarity(accessibility, mobile, guidelines, developers, pair=android-apple) = 27.13% @ §3 p5 l42-46 -- 35 participants; most common two-guideline combination
      familiarity(accessibility, mobile, guidelines, developers) depends-on platform @ §3 p5 l66-72 -- chi-square test of platform × guideline familiarity: χ²(5) = 31.65, p < 0.05; "the platform a developer specializes in may influence their accessibility knowledge" -- SPECFAIL:STATISTICS
        familiarity(accessibility, mobile, guidelines, developers, platform=ios, guideline=apple) = 81.33% @ §3 p5 l52-53 -- 61 of 75 iOS developers
        familiarity(accessibility, mobile, guidelines, developers, platform=ios, guideline=android) = 39 developers @ §3 p5 l54-56 -- of 75; 15 aware of WCAG, 8 unfamiliar with any
        familiarity(accessibility, mobile, guidelines, developers, platform=android, guideline=android) = 80.52% @ §3 p5 l60-61 -- 62 of 77 Android developers
        familiarity(accessibility, mobile, guidelines, developers, platform=android, guideline=apple) = 39 developers @ §3 p5 l62-64 -- of 77; 18 aware of WCAG, 9 unfamiliar with any
    explain(features(accessibility, mobile)) @ §1.1 p2 l33-39 -- RQ2a: which accessibility features are implemented (survey Q13-Q15)
      adoption(accessibility, mobile, developers) = 100 developers @ §3 p5 l11-21 -- Q13: 76.34% of software-type selections named mobile apps (18 web, 5 desktop, 8 other); 10 respondents never implemented accessibility for mobile
      features(accessibility, mobile, developers) = text-focused @ abstract p1 l25-26 §3 p6 l16-18 -- "developers primarily implement text-related accessibility features": resizable text, text-to-speech, screen reader compatibility; §5 p10 l26-33: most features address visual impairments, little for motor, cognitive or hearing -- SPECFAIL:NO-NUMBER
        features(accessibility, mobile, developers, feature=resizable-text) = 11.67% @ §3 table2 p5 l28-29 -- 65 responses; shares are of all Q14 feature selections
        features(accessibility, mobile, developers, feature=text-to-speech) = 10.77% @ §3 table2 p5 l30 -- 60 responses
        features(accessibility, mobile, developers, feature=screen-reader) = 9.52% @ §3 table2 p5 l31-32 -- 53 responses
        features(accessibility, mobile, developers, feature=keyboard) = 8.44% @ §3 table2 p5 l33-34 -- 47 responses
        features(accessibility, mobile, developers, feature=alt-text) = 8.26% @ §3 table2 p5 l34-35 -- 46 responses
        features(accessibility, mobile, developers, pair=resizable-text-screen-reader) = 41 developers @ §3 p5 l53-57 -- most common two-feature combination; most frequent triad adds text-to-speech (26)
      features(accessibility, mobile, developers, count) = 5.51 features @ §3 p5 l51-53 -- mean number of Q14 features per participant
      features(accessibility, mobile, developers, count) increasing-in familiarity @ §3 p5 l74-79 -- guideline familiarity vs number of features implemented: ANOVA F = 13.51, p < 0.05; Spearman ρ = 0.39, p < 0.05; RQ2 summary p6 l20-21 -- SPECFAIL:STATISTICS
    find(challenges(accessibility, mobile)) @ §1.1 p2 l33-39 -- RQ2b: obstacles impeding accessibility implementation (Q16 yes/no, Q17 free text) -- SPECFAIL:NO-VERB the paper categorises reported challenges; find() is for defects
      challenges(accessibility, mobile, developers) = 50.91% @ §3 p5 l83-85 -- 56 of 110 answered "Yes" to having faced challenges; 45 (40.91%) "No"
      challenges(accessibility, mobile, developers) ∈ {technical, organizational, ecosystem} @ §3 p6 l4-7 §1.2 p2 l17-21 -- a three-level categorization of implementation barriers, offered as a contribution; the ecosystem level is new relative to [7, 19, 38] (§4.3 p10 l4-7) -- SPECFAIL:INSTRUMENT
        challenges(accessibility, mobile, developers, technical, theme=api-limitations) = 17 responses @ §3 p6 l9-11 -- limitations of vendor APIs and third-party/cross-platform frameworks; abstract p1 l26-27 -- SPECFAIL:EVIDENCE-KIND
        challenges(accessibility, mobile, developers, technical, theme=implementation) = 16 responses @ §3 p6 l21-30 -- complex UI components, dynamic content, text scalability, colour, screen readers, refactoring
        challenges(accessibility, mobile, developers, organizational, theme=business-constraints) = 14 responses @ §3 p6 l32-35 -- time, stakeholder interest, budget; accessibility as an afterthought
        challenges(accessibility, mobile, developers, ecosystem, theme=documentation) = 10 responses @ §3 p6 l45-53 -- inadequate or outdated documentation
        challenges(accessibility, mobile, developers, ecosystem, theme=fragmentation) = 9 responses @ §3 p6 l54-61 -- Android and iOS versions and hardware
        challenges(accessibility, mobile, developers, theme=inclusive-design) = 7 responses @ §3 p6 l4-10 -- designing for diverse disabilities; knowledge gaps and cross-device testing had three or fewer responses (p6 l11-15)
      challenges(accessibility, mobile, developers, prior-work) ? @ §4.3 p10 l4-7 -- "we confirm prior findings on obstacles such as time, training, and tool gaps" [7, 19, 38] and add an ecosystem-level dimension -- SPECFAIL:NO-VERB confirm/replicate
    explain(testing(accessibility, mobile)) @ §1.1 p2 l40-44 §1.2 p2 l10-13 -- RQ3: when, how and by whom accessibility testing is done (Q18-Q22)
      testing(accessibility, mobile, developers, sdlc) = late @ abstract p1 l23-25 §3 p8 l35-37 -- "compliance testing late in the development process"; RQ3 summary: "mid-to-late development phases, with limited early-phase and continuous testing"; free-text Q19, 9 responses discarded (footnote 4) -- SPECFAIL:NO-NUMBER
        testing(accessibility, mobile, developers, sdlc, phase=testing) = 31 responses @ §3 p7 l26-28 -- QA phase; many delegate to dedicated testers (p7 l29-33)
        testing(accessibility, mobile, developers, sdlc, phase=development) = 28 responses @ §3 p7 l26-28
        testing(accessibility, mobile, developers, sdlc, phase=pre-release) = 18 responses @ §3 p7 l34-37 -- "after development", "before release"
        testing(accessibility, mobile, developers, sdlc, phase=start) = 9 responses @ §3 p7 l43-46 -- feasibility, requirements and design reviews
        testing(accessibility, mobile, developers, sdlc, phase=all) = 6 responses @ §3 p7 l46-48 -- "all phases", "at every stage"
        testing(accessibility, mobile, developers, sdlc, phase=post-deployment) = 4 responses @ §3 p7 l4-6
        testing(accessibility, mobile, developers, sdlc, phase=none) = 7 responses @ §3 p7 l9-11 -- do not test for accessibility
      testing(accessibility, mobile, developers, techniques) ∈ {manual, automated, assistive-technology, user-testing} @ §3 p7 l14-19 -- Q20 multi-choice; shares are of 204 selections
        testing(accessibility, mobile, developers, techniques, technique=manual) = 43.14% @ §3 p7 l14-15 -- 88 participants
        testing(accessibility, mobile, developers, techniques, technique=automated) = 22.55% @ §3 p7 l15-16 -- 46 participants
        testing(accessibility, mobile, developers, techniques, technique=assistive-technology) = 13.24% @ §3 p7 l16-17 -- 27 participants; screen readers, switches
        testing(accessibility, mobile, developers, techniques, technique=user-testing) = 9.80% @ §3 p7 l17-18 §3 p8 l38 -- 20 participants test with users with disabilities; RQ3 summary "only 9.8%" (20/110 = 18% of respondents)
        testing(accessibility, mobile, developers, techniques, count) increasing-in familiarity @ §3 p7 l21-23 -- guideline familiarity vs number of techniques: ANOVA F = 15.37, p < 0.05; Spearman ρ = 0.44, p < 0.05 -- SPECFAIL:STATISTICS
      issues(accessibility, mobile, user-reported, developers) = vision @ §3 p8 l40-41 §3 p6 l29-31 -- RQ3a: "end-users often report vision-related issues"; thematic analysis of Q18 -- SPECFAIL:NO-NUMBER
        issues(accessibility, mobile, user-reported, developers, theme=vision) = 9 responses @ §3 p6 l29-37 -- screen readers not announcing elements, contrast, text size, missing alt text
        issues(accessibility, mobile, user-reported, developers, theme=hearing) = 2 responses @ §3 p6 l49-52
        issues(accessibility, mobile, user-reported, developers, theme=motor) = 2 responses @ §3 p6 l59-61
        issues(accessibility, mobile, user-reported, developers, theme=platform) = 3 responses @ §3 p7 l7-13 -- e.g. Apple's review blocking a needed accessibility usage
        issues(accessibility, mobile, user-reported, developers, theme=positive) = 1 responses @ §3 p7 l14-18
      improvements(accessibility, mobile, tools, developers) ∈ {tooling, usability, ai-ml, knowledge} @ §3 p7 l24-53 -- RQ3c: desired improvements to accessibility tools (Q21); 7 responses discarded, 3 wanted nothing (footnote 5)
        improvements(accessibility, mobile, tools, developers, theme=tooling) = 12 responses @ §3 p7 l33-41 -- IDE integration, cross-device resources, APIs, affordable automated testing, user simulation
        improvements(accessibility, mobile, tools, developers, theme=usability) = 6 responses @ §3 p7 l42-46
        improvements(accessibility, mobile, tools, developers, theme=ai-ml) = 4 responses @ §3 p7 l47-52 -- LLM code suggestions, detecting elements missing accessibility attributes
        improvements(accessibility, mobile, tools, developers, theme=knowledge) = 4 responses @ §3 p7 l52-55 -- better documentation and examples
      resources(accessibility, mobile, developers) ∈ {official-docs, blogs, videos, community, formal, ai-chatbot} @ §3 table3 p8 l4-34 -- RQ3c: resources used to learn about accessibility (Q22, free text)
        resources(accessibility, mobile, developers, resource=official-docs) = 58 developers @ §3 table3 p8 l8-9 -- Google/Apple documentation
        resources(accessibility, mobile, developers, resource=blogs) = 21 developers @ §3 table3 p8 l10
        resources(accessibility, mobile, developers, resource=videos) = 13 developers @ §3 table3 p8 l12
        resources(accessibility, mobile, developers, resource=community) = 11 developers @ §3 table3 p8 l14 -- Stack Overflow, senior developers
        resources(accessibility, mobile, developers, resource=formal) = 8 developers @ §3 table3 p8 l15-16
        resources(accessibility, mobile, developers, resource=ai-chatbot) = 6 developers @ §3 table3 p8 l18 -- ChatGPT; "an emerging reliance on AI-based tools" §4.3 p10 l56-58
    explain(adoption(accessibility, mobile, nonadopters)) @ §1.1 p2 l45-52 §3 p8 l49-57 -- RQ4: what prevents the 10 non-adopters and what would enable adoption (Q23, Q24 free text) -- SPECFAIL:POPULATION
      barriers(accessibility, mobile, nonadopters) ∈ {lack-of-requirements, limited-experience, feature-prioritization} @ §3 p8 l29-33 -- RQ4 summary; abstract p1 l26-27 "organizational constraints"
        barriers(accessibility, mobile, nonadopters, theme=lack-of-requirements) = 4 responses @ §3 p8 l61-67 -- "No requirement from product team"
        barriers(accessibility, mobile, nonadopters, theme=limited-experience) = 3 responses @ §3 p8 l69-75
        barriers(accessibility, mobile, nonadopters, theme=feature-prioritization) = 2 responses @ §3 p8 l4-9 -- MVP-stage apps
      enablers(accessibility, mobile, nonadopters) ∈ {formal-requirements, professional-development} @ §3 p8 l29-33 -- RQ4 summary: include accessibility in product requirements, improve developer skills
        enablers(accessibility, mobile, nonadopters, theme=formal-requirements) = 6 responses @ §3 p8 l13-23
        enablers(accessibility, mobile, nonadopters, theme=professional-development) = 3 responses @ §3 p8 l24-28
    explain(practices(accessibility, mobile)) @ §1.1 p2 l54-62 §1.2 p2 l14-16 -- RQ5: how practices vary by platform specialization (iOS vs Android) and developer experience (junior/mid/senior) -- SPECFAIL:HUMAN-SUBJECT the varied factors are the respondents' platform and seniority; there is no system
      practices(accessibility, mobile, developers) increasing-in experience @ §3 p9 l59-64 abstract p1 l28-29 -- RQ5 summary: "accessibility practices improve with experience": juniors basic features and late testing, mid-level broader features, seniors integrate across the SDLC; §5 p10 l39-53 "experience matters, but it's not enough" -- SPECFAIL:HUMAN-SUBJECT
        features(accessibility, mobile, developers, count) increasing-in experience @ §3 p9 l51-57 -- one-way ANOVA of features implemented across junior/mid/senior: F(2, N) = 3.03, p = 0.052, "marginally significant"; the trend is read as seniors engaging more -- SPECFAIL:STATISTICS
          note: p = 0.052 is above the paper's own 0.05 threshold; the direction is asserted from the group means, not established by the test
        familiarity(accessibility, mobile, guidelines, developers, experience=junior, guideline=none) = 6 developers @ §3 p9 l4-6 -- of 15 junior developers; only 2 familiar with multiple guidelines
        familiarity(accessibility, mobile, guidelines, developers, experience=mid, guideline=multiple) = 24 developers @ §3 p9 l17-18 -- of 47 mid-level developers
        familiarity(accessibility, mobile, guidelines, developers, experience=senior, guideline=multiple) = 19 developers @ §3 p9 l32-33 -- of 48 senior developers; 3 with no familiarity
        challenges(accessibility, mobile, developers, experience=junior, theme=library-constraints) = 4 responses @ §3 p9 l6-11 -- most juniors reported no challenge, "likely reflecting limited awareness"
        challenges(accessibility, mobile, developers, experience=mid, theme=library-limitations) = 7 responses @ §3 p9 l18-21 -- 6 unclear documentation, 5 organizational deprioritization
        challenges(accessibility, mobile, developers, experience=senior, theme=complex-ui) = 11 responses @ §3 p9 l34-39 -- 9 business constraints, 5 platform fragmentation; "shifted from technical issues to systemic and architectural concerns"
        testing(accessibility, mobile, developers, sdlc, experience=junior) = late @ §3 p9 l11-14 -- QA and pre-release for 6, post-release for 1; mostly manual testing, little automation -- SPECFAIL:NO-NUMBER
        testing(accessibility, mobile, developers, sdlc, experience=mid, phase=development) = 18 developers @ §3 p9 l21-25 -- 17 during QA, 7 pre-release; only 4 throughout the SDLC, 3 in planning
        testing(accessibility, mobile, developers, sdlc, experience=senior, phase=development) = 21 developers @ §3 p9 l39-41 -- 12 during QA, 6 in planning, 2 at every stage
        testing(accessibility, mobile, developers, techniques, experience=senior, technique=manual) = 40 developers @ §3 p9 l41-44 -- 18 automation tools, 15 assistive technologies, 10 user feedback; "testing diversity increases with developer experience" §4.3 p10 l52-55
      practices(accessibility, mobile, developers) depends-on platform @ §3 p8 l43-68 §5 p10 l15-24 -- iOS: framework limitations from Apple's closed ecosystem; Android: fragmentation across manufacturers and OS versions; abstract p1 l27-28 "novel platform-specific barriers" -- SPECFAIL:NO-SUBJECT iOS and Android developers are two populations, neither is a baseline
        challenges(accessibility, mobile, developers, platform=ios, theme=framework-limitations) = 11 responses @ §3 p8 l43-46 -- also 11 technical implementation, 9 organizational, 6 documentation
        challenges(accessibility, mobile, developers, platform=android, theme=framework-limitations) = 14 responses @ §3 p8 l52-58 -- also 12 organizational, 10 technical implementation, 1 knowledge gap
        testing(accessibility, mobile, developers, sdlc, platform=ios, phase=development) = 29 developers @ §3 p8 l46-48 -- 22 during QA, 11 before release
        testing(accessibility, mobile, developers, sdlc, platform=android, phase=development) = 30 developers @ §3 p8 l60-62 -- 21 during testing, 12 pre-release
        testing(accessibility, mobile, developers, techniques, platform=ios, technique=manual) = 61 developers @ §3 p8 l48-50 -- 33 automated tools, 7 no formal testing
        testing(accessibility, mobile, developers, techniques, platform=android, technique=manual) = 65 developers @ §3 p8 l64-68 -- 36 automated tools, 10 no testing
    explain(debt(accessibility, mobile)) @ §5 p11 l10-22 -- the paper proposes "accessibility debt", a form of technical debt accumulated by deferring accessibility to late SDLC stages -- SPECFAIL:NO-VERB propose
      debt(accessibility, mobile, developers) ? @ §5 p11 l14-17 -- asserted from respondents' reports of late or absent testing; not measured; future work item (p11 l7-15)
    enable(usability(accessibility, mobile, practice)) @ abstract p1 l30-32 §5 p11 l23-59 -- "actionable steps for various stakeholders": educators, tool and platform vendors, developers and organizations, researchers -- SPECFAIL:NO-VERB recommend
      usability(accessibility, mobile, practice, sdlc) ? @ §5 p11 l48-51 -- "accessibility should be prioritized throughout the SDLC, not just during QA"; a recommendation, not a measured property
