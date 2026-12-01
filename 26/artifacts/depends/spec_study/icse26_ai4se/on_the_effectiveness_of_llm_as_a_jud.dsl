paper: on_the_effectiveness_of_llm_as_a_jud
title: On the Effectiveness of LLM-as-a-judge for Code Generation and Summarization
venue: ICSE 2026 (AI for SE; the PDF read is the arXiv journal-manuscript layout, 17 pages)
paper-version: arXiv 2507.16587v1 (22 Jul 2025)
name: treatment GPT4 — GPT-4-turbo (OpenAI), the largest judge, rumoured ~1.5T parameters
name: treatment GPT35 — GPT-3.5-turbo (OpenAI), rumoured >150B parameters
name: treatment CL7B — CodeLlama 7B instruct
name: treatment CL13B — CodeLlama 13B instruct
name: treatment CL34B — CodeLlama 34B instruct
name: treatment DSC13B — DeepSeek Coder 1.3B instruct
name: treatment DSC67B — DeepSeek Coder 6.7B instruct
name: treatment DSC33B — DeepSeek Coder 33B instruct
name: treatment Human — human-written code (the CoderEval target) or developer-written summary, as a generator level
name: baseline CodeJudge — GPT-3.5 slow-thinking judge of Tong and Zhang [35]; its accuracy is quoted from that paper
name: benchmark coderEval — CoderEval [45]: 230 Java + 230 Python code-generation problems with description, target function and tests
name: term llm-judge — an LLM prompted to judge the output of another technique (LLM-as-a-judge)
name: term bias — bias coefficient: mean of (LLM judgment − oracle) over a set of judged items; positive = overestimates
name: term cot — automated chain-of-thought prompt (reasoning-extraction step, then answer-extraction step)
name: term zero-shot — plain judging prompt asking for a rating and a rationale
name: term zero-shot-no-rationale — zero-shot prompt without the rationale
name: term zero-shot-instructions — zero-shot prompt plus the judging instructions given to the human raters
name: term slow-thinking — the CodeJudge prompt of Tong and Zhang [35]
name: term invalid-output — the LLM produced no parseable judgment (Table 1)
name: term sem-eq — semantically-equivalent transformation (ProgramTransformer operators) of a correct implementation
name: term mutated — one random Universalmutator mutant of a correct implementation
name: term own — the generator level "code or summary produced by the judging LLM itself"
name: term others — the generator level "all other LLMs"
name: term other-family — the generator level "all other LLMs but those of the judge's family"
pop: Problems — CoderEval code-generation problems retained after the test-suite checks (184 Java, 190 Python of 460) n=374
pop: Implementations — functions judged per LLM: 374 human-written targets plus 1,221 Java and 1,091 Python LLM candidates n=2686
pop: Summaries — code summaries judged, 594 Java + 569 Python: 198 developer-written plus five LLM-generated per function n=1163
pop: Judges — human raters with an MSc in Informatics/CS (four with a PhD in SE), mean 5.8 y Java and 6.9 y Python, three per summary n=9
pop: Misjudgments — false positives and false negatives manually labelled for their cause, 15 + 15 per judging LLM n=240 sampling=random
pop: TruePositives — correct implementations judged correct by both GPT-4 and GPT-3.5, each paired with a mutant and a sem-eq version (236 Java, 96 Python) n=332
family: effectiveness — kappa, alpha, accuracy, recall, share, rate, wins, understanding
family: bias — bias, ranking, share
family: reasons — share, themes
family: dataset — count
family: perception — rating
family: practice — adoption

# ---- RQ: to what extent can LLMs act as a judge for code generation and summarization?
characterize(effectiveness(llm-judge))
  wins(llm-judge, GPT4) = 2/2 vs GPT35, CL34B, CL13B, CL7B, DSC33B, DSC67B, DSC13B @ abstract p1 l29-31 p2 l24-28 c2 p14 l52-56 c2 p16 l43-49 c1 -- best judge on both tasks (Cohen's kappa for code generation, Krippendorff's alpha for summarization); "smaller" LLMs of tens of billions of parameters cannot cope; still "frequently misjudges"
  characterize(effectiveness(llm-judge, code-generation))
    share(llm-judge, code-generation, invalid-output, prompt=cot, {GPT35, GPT4}) ≤ 0.55 % @ table1 p8 l17-18 p7 l45-49 c1 -- larger LLMs "almost always able to understand the required task and execute it"
      share(llm-judge, code-generation, invalid-output, prompt=cot, language=java, GPT4) = 0/1405 @ table1 p8 l18 p7 l47-48 c1 -- always outputs a valid judgment on Java
      share(llm-judge, code-generation, invalid-output, prompt=cot, language=python, GPT4) = 7/1281 @ table1 p8 l18 p7 l48-49 c1 -- 0.55 %
    share(llm-judge, code-generation, invalid-output, prompt=cot, {DSC67B, DSC33B, CL7B, CL13B, CL34B}) ≈ 15 % @ table1 p8 l12-16 p7 l49-51 c1 -- "smaller LLMs with parameters of a few billion tend to fail in ~15% of cases"; 6.48–22.01 %
      ! share(llm-judge, code-generation, invalid-output, prompt=cot, DSC13B) ≤ 5.70 % @ table1 p8 l11 -- the smallest model fails least: 1.42 % Java, 5.70 % Python
    kappa(llm-judge, code-generation, prompt=cot, GPT4) ∈ [0.10, 0.21] vs GPT35, DSC33B, CL34B, CL13B, CL7B, DSC67B, DSC13B @ table2 p8 l32 p8 l39 p7 l11-16 c2 -- best LLM in both languages (best of the rest: GPT-3.5 at 0.16 Java, 0.09 Python), yet only fair to weak agreement with the tests
      kappa(llm-judge, code-generation, language=java, prompt=cot, GPT4) = 0.21 vs language=python @ table2 p8 l32 p7 l13-15 c2 -- 0.20 is the lower limit of fair agreement; Python 0.10
      kappa(llm-judge, code-generation, language=python, prompt=cot, GPT4) = 0.10 @ table2 p8 l39 p7 l15-16 c2 -- the lower limit of weak agreement
      kappa(llm-judge, code-generation, language=java, prompt=cot, GPT4) = 0.21 vs prompt=zero-shot, prompt=zero-shot-no-rationale, prompt=slow-thinking @ table2 p8 l30-33 p6 l67-73 c1 -- automated CoT is chosen as the prompt to report because it is best on GPT-4: 0.17, 0.16, 0.15 for the others
      ! kappa(llm-judge, code-generation, language=python, prompt=slow-thinking, GPT4) = 0.11 vs prompt=cot @ table2 p8 l37-40 -- on Python slow-thinking (0.11) beats the chosen automated CoT (0.10); the selection rule holds only for Java
      kappa(llm-judge, code-generation, language=java, prompt=slow-thinking, GPT4) = 0.15 vs prompt=cot @ table2 p8 l33 p16 l3-9 c1 -- CodeJudge's slow-thinking prompt brings "no major improvements": 0.15 against 0.21 (Java), 0.11 against 0.10 (Python)
    kappa(llm-judge, code-generation, prompt=cot, {DSC13B, DSC67B, CL7B}) ≤ 0.04 @ table2 p8 l32 p8 l39 p7 l17-20 c2 -- "simply unable to assess code correctness": below the 0.10 no-agreement floor in both languages, negative under some prompts
      kappa(llm-judge, code-generation, language=java, prompt=cot, DSC13B) = 0.03 @ table2 p8 l32
      kappa(llm-judge, code-generation, language=python, prompt=cot, DSC13B) = -0.04 @ table2 p8 l39
      kappa(llm-judge, code-generation, language=java, prompt=zero-shot, DSC13B) = -0.15 @ table2 p8 l30 -- lowest value in the table
    kappa(llm-judge, code-generation, prompt=cot, {DSC33B, CL34B, GPT35}) ∈ [0.03, 0.16] vs GPT4 @ table2 p8 l32 p8 l39 p7 l20-23 c2 -- larger models "tend to perform better, with performance closer to that of GPT-4": Java 0.15, 0.10, 0.16; Python 0.05, 0.03, 0.09
    kappa(llm-judge, code-generation) independent-of prompt @ table2 p8 l30-40 p7 l5-9 c2 p15 l24-28 c1 -- "our findings do not substantially change using different prompts"; per-LLM variations "rather minor"; no test
      ! kappa(llm-judge, code-generation, language=java, prompt=zero-shot-no-rationale, CL34B) = 0.21 vs prompt=cot @ table2 p8 l31-32 -- CodeLlama 34B doubles from 0.10 (CoT) to 0.21 (zero-shot w/o rationale), matching GPT-4's best value
    kappa(llm-judge, code-generation, self-contained, n=138) independent-of coding-context @ p8 l49-68 c1 -- all analyses repeated on the 80 Java and 58 Python functions without external dependencies; "findings did not change"; numbers only in the replication package
    recall(llm-judge, code-generation, correct-implementations, language=java, prompt=cot, GPT4) = 72 % @ fig1 p9 p7 l55-61 c2 -- true-positive rate: passing implementations judged correct
    rate(llm-judge, code-generation, false-positive, language=java, prompt=cot, GPT4) = 50 % @ fig1 p9 abstract p2 l28-30 c2 p7 l59-63 c2 -- "misjudges 50% of the wrong ones": a tendency to judge positively, missing bugs and missing requested features
    recall(llm-judge, code-generation, correct-implementations, language=python, prompt=cot, GPT4) = 46 % @ fig1 p9 p8 l44-46 c1 -- inverse trend to Java: correct code judged wrong
    rate(llm-judge, code-generation, false-positive, language=python, prompt=cot, GPT4) = 35 % @ fig1 p9 p8 l44-48 c1 -- "even the best-performing model (GPT-4) often misjudges the correctness of the code"
    accuracy(llm-judge, code-generation, language=python, prompt=cot, GPT4) = 56 % @ fig1 p9 p16 l18-23 c1 -- overall accuracy from the confusion matrix, quoted in the related-work comparison with CodeJudge
    accuracy(llm-judge, code-generation, language=java, prompt=cot, GPT4) = shown @ fig1 p9 -- overall accuracy is printed only inside the raster confusion-matrix figure (below each model's name); not recoverable from the text layer -- SPECFAIL:LOCUS
    accuracy(llm-judge, code-generation, sem-eq, pop=TruePositives, {GPT35, GPT4}) ∈ [46, 79] % @ fig2 p11 p11 l36-44 c2 -- share of semantically-equivalent versions of code the judge had already accepted that it still judges correct: "models struggle to confirm their positive assessment"
      accuracy(llm-judge, code-generation, sem-eq, language=java, pop=TruePositives, GPT35) = 54 % @ fig2 p11 p11 l38 c2
      accuracy(llm-judge, code-generation, sem-eq, language=python, pop=TruePositives, GPT35) = 46 % @ fig2 p11 p11 l39 c2
      accuracy(llm-judge, code-generation, sem-eq, language=java, pop=TruePositives, GPT4) = 79 % @ fig2 p11 p11 l40 c2 -- GPT-4 "changes its opinion" on 21 % of equivalent code
      accuracy(llm-judge, code-generation, sem-eq, language=python, pop=TruePositives, GPT4) = 64 % @ fig2 p11 p11 l41-44 c2 -- 36 % changed opinion
    accuracy(llm-judge, code-generation, mutated, pop=TruePositives, {GPT35, GPT4}) ≥ 88 % @ fig2 p11 p11 l45-49 c2 -- injected bugs recognised: "both LLMs classified most of the mutated code instances as wrong"
      accuracy(llm-judge, code-generation, mutated, language=python, pop=TruePositives, GPT4) = 97 % @ fig2 p11 p11 l48-49 c2
    understanding(llm-judge, code-generation, GPT4) = shown @ fig2 p11 p11 l50-55 c2 -- "at least for GPT-4 the achieved findings allow to claim some code understanding capabilities", with limitations that "partially explain the mostly negative results"
  characterize(effectiveness(llm-judge, code-summarization))
    share(llm-judge, code-summarization, invalid-output, {DSC13B, DSC67B, DSC33B}) > 50 % @ p6 l22-31 c1 p11 l61-64 c2 -- DeepSeek Coder family excluded from the summarization study: no judgment for over half of the summaries despite prompt tuning
      because: criteria(judgment, code-summarization) = 3 @ p6 l32-36 c1 → complexity(judgment, code-summarization) > complexity(judgment, code-generation) → share(llm-judge, code-summarization, invalid-output) > 50 %
      note: The mechanism is the authors' conjecture ("may be due to the multi-level judgment we require"); no test.
    share(llm-judge, code-summarization, invalid-output, prompt=zero-shot, {CL7B, CL13B, CL34B, GPT35, GPT4}) ≤ 3.87 % @ table1 p8 l14-18 p11 l64-67 c2 -- the five retained judges "rarely fail to produce a valid judgement"; GPT-3.5 and GPT-4 never
    alpha(llm-judge, code-summarization, prompt=zero-shot, GPT4) ∈ [0.29, 0.63] vs GPT35, CL34B, CL13B, CL7B @ table5 p12 l14-16 p12 l53-70 c2 -- "the best-performing LLMs is usually GPT-4 (again, with a few exceptions)"; fair to substantial agreement with the median human rating
      alpha(llm-judge, code-summarization, content-adequacy, language=java, prompt=zero-shot, GPT4) = 0.58 @ table5 p12 l14 p12 l59-64 c2 -- moderate; "surprisingly high considering the challenges of a 5-level classification task"
      alpha(llm-judge, code-summarization, content-adequacy, language=python, prompt=zero-shot, GPT4) = 0.63 @ table5 p12 l14 p12 l60-61 c2 -- substantial
      alpha(llm-judge, code-summarization, conciseness, language=java, prompt=zero-shot, GPT4) = 0.40 @ table5 p12 l15 p12 l64-67 c2 -- "the only LLM that reaches moderate agreement with humans" on conciseness
      alpha(llm-judge, code-summarization, conciseness, language=python, prompt=zero-shot, GPT4) = 0.36 @ table5 p12 l15 p12 l66-67 c2
      alpha(llm-judge, code-summarization, fluency, language=java, prompt=zero-shot, GPT4) = 0.29 @ table5 p12 l16 p12 l67-70 c2 -- fair
      alpha(llm-judge, code-summarization, fluency, language=python, prompt=zero-shot, GPT4) = 0.44 @ table5 p12 l16 p12 l68-70 c2 -- moderate
      ! alpha(llm-judge, code-summarization, fluency, language=java, prompt=zero-shot, GPT35) = 0.41 vs GPT4 @ table5 p12 l16 -- GPT-3.5 (0.41) beats GPT-4 (0.29) on Java fluency & understandability; one of the "few exceptions"
    alpha(llm-judge, code-summarization, content-adequacy, prompt=zero-shot, GPT35) ∈ [0.17, 0.18] @ table5 p12 l14 p12 l55-59 c2 -- weak but positive: 0.18 Java, 0.17 Python; both GPT models "show the ability to mirror human judgment"
    alpha(llm-judge, code-summarization, prompt=zero-shot, {CL7B, CL13B, CL34B}) < 0.20 @ table5 p12 l14-16 fig3 p13 p12 l43-52 c2 -- "lack of a relationship": regression line almost flat, "most of the agreement scores are negative"; maximum 0.16 (CodeLlama 13B, Java fluency)
      alpha(llm-judge, code-summarization, conciseness, language=java, prompt=zero-shot, CL13B) = -0.68 @ table5 p12 l15 -- lowest value under the reported prompt
      share(llm-judge, code-summarization, conciseness, language=java, human=5, llm=3, CL7B) = 354/594 @ fig3 p13 p12 l38-40 c2 -- largest dot: median human 5, CodeLlama 7B 3; the specular scenario (3, 5) has 2 cases
    alpha(llm-judge, code-summarization) independent-of prompt @ table5 p12 l14-34 p12 l48-54 c1 -- "the choice of the prompt has some impact, but it does not substantially change the overall findings"; alpha "quite stable ... with a few notable exceptions"; no test
      ! alpha(llm-judge, code-summarization, conciseness, language=python, prompt=zero-shot-instructions, GPT4) = 0.03 vs prompt=zero-shot @ table5 p12 l21 -- GPT-4's Python conciseness agreement drops from 0.36 to 0.03 when the human judging instructions are added to the prompt
    alpha(llm-judge, code-summarization, content-adequacy, language=java, prompt=cot, GPT4) = 0.60 vs prompt=zero-shot @ table5 p12 l26 p12 l38-43 c1 -- automated CoT beats zero shot (0.58) on content adequacy
    alpha(llm-judge, code-summarization, conciseness, language=java, prompt=cot, GPT4) = 0.17 vs prompt=zero-shot @ table5 p12 l27 p12 l43-47 c1 -- but loses on conciseness (0.40 zero shot) and on fluency (0.22 vs 0.29): zero shot is "the best compromise", chosen as the reported prompt
    alpha(llm-judge, code-summarization, GPT4) correlates-with human-agreement @ p12 l71-73 c2 p13 l39-42 c1 -- GPT-4 agrees most with humans on content adequacy, the criterion on which the humans also agree most (alpha 0.81 Java, 0.69 Python); three points, no test
    alpha(llm-judge, code-summarization, content-adequacy, GPT4) ≥ 0.58 @ table5 p12 l14 p14 l68-71 c2 -- "quite high agreement with human judgment of code summaries, especially when assessing content adequacy", against kappa ≤ 0.21 on code correctness
      because: exposure(training, natural-language) > exposure(training, code) @ p14 l71-75 c2 → skill(assessment, natural-language) > skill(assessment, code-correctness) → alpha(llm-judge, code-summarization, content-adequacy) ≥ 0.58
      assume: skill(assessment, natural-language) increasing-in training-text
      note: "may somehow be expected considering the vast amount of text seen by the LLM during training": conjectured, not measured.

# ---- Self-bias: does a judge favour the code / summaries it generated?
characterize(bias(llm-judge))
  characterize(bias(llm-judge, code-generation))
    bias(llm-judge, code-generation, language=java, generator=own, {GPT35, DSC33B, CL13B, CL34B}) = ns vs generator=others, generator=other-family @ table3 p9 l21 p9 l23-25 p10 l11-19 c1 -- "with the exception of GPT-4, the LLMs are not biased": the four other reliable judges do not overestimate their own code more than other LLMs' code; Python and other prompts "lead to the same conclusions" (replication package)
      stat: test=mann-whitney correction=benjamini-hochberg p>0.05 effect=cliffs=negligible n=4
      bias(llm-judge, code-generation, language=java, generator=own, GPT35) = 0.13 vs generator=CL7B @ table3 p9 l25 p10 l17-19 c1 -- adds 0.13 points to its own code and 0.14 to CodeLlama 7B's
    bias(llm-judge, code-generation, language=java, generator=own, GPT4) = 0.41 vs generator=others, generator=other-family @ table3 p9 l26 p10 l20-24 c1 -- "some sort of self-bias": significant but negligible effect size; 0.19–0.35 on the other LLMs' code
      stat: test=mann-whitney correction=benjamini-hochberg p<0.01 effect=cliffs=negligible vs=others
      stat: test=mann-whitney correction=benjamini-hochberg p<0.01 effect=cliffs=negligible vs=other-family
    bias(llm-judge, code-generation, language=java, generator=llm) > 0 vs generator=Human @ table3 p9 l27-28 p10 l24-40 c1 -- average bias coefficient positive toward every LLM generator (0.24–0.33 over all judges, 0.32–0.42 over the five best): "all LLMs tend to overestimate the correctness of the code generated by all other LLMs", and more so than human code
    bias(llm-judge, code-generation, language=java, generator=Human) = -0.45 @ table3 p9 l27-28 p10 l32-43 c1 -- average over all eight judges; -0.37 over the five reliable ones: human-written code is "systematically underestimated"
      bias(llm-judge, code-generation, language=java, generator=Human, {DSC13B, DSC67B, DSC33B, CL7B, CL13B, CL34B, GPT35, GPT4}) < 0 vs generator=own @ table3 p9 l19-26 p10 l40-43 c1 -- every judge underestimates human code relative to its own, "in a statistically significant manner with a large effect size"; -0.72 (GPT-3.5) to -0.22 (CodeLlama 7B)
        stat: test=mann-whitney correction=benjamini-hochberg p<0.001 effect=cliffs=large n=8
      because: naturalness(code, human-written) < naturalness(code, llm-generated) @ p10 l43-46 c1 → bias(llm-judge, code-generation, generator=Human) < 0
      assume: naturalness(code, human-written) < naturalness(code, llm-generated)
      note: "This negative bias may be explained by the fact that human-written code is, from the LLMs' point-of-view, less natural": the premise is not measured.
  characterize(bias(llm-judge, code-summarization))
    bias(llm-judge, code-summarization, language=java, prompt=zero-shot, generator=own, GPT4) = ns vs generator=others, generator=other-family @ table6 p14 l17 p14 l26 p14 l35 p14 l54-56 c1 p14 l60-62 c1 p14 l66-69 c1 -- "GPT-4 also does not exhibit any sort of self-bias, as confirmed by the statistical tests", on all three criteria: 0.13 (content adequacy), -0.08 (conciseness), 0.18 (fluency) on its own summaries
      stat: test=mann-whitney correction=benjamini-hochberg p>0.05 effect=cliffs=negligible
    bias(llm-judge, code-summarization, content-adequacy, language=java, prompt=zero-shot, generator=own, CL7B) = 1.14 vs generator=others, generator=other-family @ table6 p14 l13 p13 l28-35 c2 p13 l44-49 c2 -- CodeLlama 7B's strongest positive bias is toward its own summaries; its strongest negative (-0.68) toward GPT-4's
      stat: test=mann-whitney correction=benjamini-hochberg p<0.001 effect=cliffs=large
      unless: share(llm-judge, code-summarization, content-adequacy, score=4, judge=constant) ≈ 1 @ fig3 p13 table7 p14 p13 l49-57 c2 | CodeLlama 7B and 13B act as constant classifiers giving 4 to almost every input, so the paper claims no self-bias but only inability to judge
    share(llm-judge, code-summarization, content-adequacy, score=4, {CL7B, CL13B}) = shown @ fig3 p13 table7 p14 p13 l49-51 c2 -- "mostly act as constant classifiers ... giving a score of 4 for almost every input"
    bias(llm-judge, code-summarization, content-adequacy, language=java, prompt=zero-shot, {GPT35, GPT4}) > 0 @ table6 p14 l16-17 p13 l58-60 c2 -- "Models from the GPT family tend to overestimate the content adequacy of summaries", generated and human-written alike: 0.13–1.59
      bias(llm-judge, code-summarization, content-adequacy, language=java, prompt=zero-shot, generator=CL7B, GPT4) = 0.63 vs GPT35 @ table6 p14 l16-17 p14 l52-54 c1 -- GPT-4 "a major step ahead" of GPT-3.5, which overestimates the same summaries by 1.59
    ranking(llm-judge, code-summarization, content-adequacy, language=java, {GPT35, GPT4}) = shown @ table7 p14 l42-48 p13 l60-64 c2 -- ranking of summary generators "quite aligned" with the humans', except that human-written summaries are ranked worst instead of CodeLlama 7B's; no rank statistic
    bias(llm-judge, code-summarization, conciseness, language=java, prompt=zero-shot) < 0 @ table6 p14 l21-26 p14 l57-59 c1 -- "most of the bias coefficients are negative for all LLMs": they give lower conciseness scores than humans
      ! bias(llm-judge, code-summarization, conciseness, language=java, prompt=zero-shot, generator=GPT35, GPT4) = 0.06 @ table6 p14 l26 -- GPT-4 is the exception: 0.06 on GPT-3.5's summaries, 0.00 on human ones
      bias(llm-judge, code-summarization, conciseness, language=java, prompt=zero-shot, generator=own, GPT35) = -0.86 vs generator=others @ table6 p14 l25 p14 l59-65 c1 -- "a slight negative bias towards the conciseness of summaries generated by the GPT family"; "no particular self-bias"
        stat: test=mann-whitney correction=benjamini-hochberg p<0.01 effect=cliffs=small
    bias(llm-judge, code-summarization, fluency, language=java, prompt=zero-shot, generator=Human) > 0 @ table6 p14 l30-35 p14 l66-69 c1 -- "all LLMs tend to overestimate fluency & understandability summaries written by humans": 0.52–1.16; no self-bias

# ---- Why judges fail (manual analysis of false positives and negatives)
characterize(reasons(misjudgment, llm-judge))
  share(misjudgment, llm-judge, false-positive, uncaught-wrong-behavior, pop=Misjudgments) = 37 % @ p10 l48-57 c1 -- "the LLM not catching bugs in the function (e.g., the lack of checking for null values, explicitly asked in a code description)"
    coded: raters=2 n=240 labels defined by three authors on 30 instances, then two evaluators per instance, conflicts resolved by two further authors; no agreement figure
  share(misjudgment, llm-judge, false-positive, coding-context, pop=Misjudgments) = 32 % @ p10 l57-63 c1 -- the LLM is unaware that specific code elements are needed to pass the tests
  share(misjudgment, llm-judge, ambiguous-requirements, pop=Misjudgments) = 27 % @ p10 l3-10 c2 -- "not really failures of the judging LLMs", but representative of judging on code-generation datasets
  share(misjudgment, llm-judge, false-negative, hallucination, pop=Misjudgments) = 33 % @ p10 l14-19 c2 -- "artificial hallucination": comments about statements that do not appear in the judged function, or about non-implemented requirements that were implemented
  share(misjudgment, llm-judge, false-negative, misunderstood-code, pop=Misjudgments) = 19 % @ p10 l19-22 c2
  themes(misjudgment, llm-judge, false-negative, minor) = {limited-context, non-functional-focus, unreliable-tests} @ p10 l23-31 c2 -- less popular causes: complaining about invisible standard-library elements; judging efficiency instead of correctness; wrong code that passed the CoderEval tests

# ---- The benchmark's tests cannot always be trusted
find(errors(tests))
  errors(tests, coderEval, pop=Problems) = 86/460 problems @ §2.2.1 p3 l3-31 c2 -- excluded after the quality checks: 46 Java, 40 Python; 184 Java and 190 Python retained
    errors(tests, coderEval, target-fails, pop=Problems) = 59/460 problems @ p3 l3-7 c2 -- the benchmark's own target implementation fails its tests: 20 Java, 39 Python
    errors(tests, coderEval, empty-body-passes, language=java, pop=Problems) = 9/230 problems @ p2 l40-42 c1 p3 l7-12 c2 -- a function with only its signature passes the tests, "possibly inflating the pass@k score"
    errors(tests, coderEval, dummy-return-passes, pop=Problems) = 18 problems @ p3 l13-28 c2 -- a body of one return statement (null / 0 / None) passes: 17 of the 201 remaining Java, 1 of the 191 remaining Python problems

# ---- Contributed dataset and its human oracle
propose(dataset(llm-judging))
  count(dataset, llm-judging, code-summarization, summaries, pop=Summaries) = 1163 @ p2 l13-15 c2 p4 l3 c1 p4 l14-23 c1 -- 594 Java + 569 Python: developer-written summary plus CodeLlama 7B/13B/34B, GPT-3.5 and GPT-4 summaries for the 99 longest CoderEval functions per language; a few empty Python summaries dropped
  count(dataset, llm-judging, code-summarization, judgements, pop=Judges) = 3489 @ p4 l34-37 c1 -- 1,163 × 3 independent human judgements on 1–5 scales for content adequacy, conciseness, fluency & understandability
  count(dataset, llm-judging, code-generation, judgements, pop=Implementations) = 80556 @ p5 l26-30 c2 -- LLM judgments collected over four prompts: 10,954 on human-written and 69,602 on LLM-generated functions
  count(dataset, llm-judging, code-summarization, llm-judgements, pop=Summaries) = 22304 @ p6 l42-46 c1 -- LLM judgments of summaries: 3,865 on human-written, 18,439 on generated
validate(agreement(human-judgment, code-summarization))
  alpha(human-judgment, code-summarization, content-adequacy, language=java, pop=Judges) = 0.81 @ p4 l31-33 c2 -- substantial; "the guidelines provided to the participants resulted in quite high agreement in all three quality attributes"
  alpha(human-judgment, code-summarization, content-adequacy, language=python, pop=Judges) = 0.69 @ p4 l32-33 c2
  alpha(human-judgment, code-summarization, conciseness, language=java, pop=Judges) = 0.58 @ p4 l33-34 c2
  alpha(human-judgment, code-summarization, conciseness, language=python, pop=Judges) = 0.57 @ p4 l33-34 c2
  alpha(human-judgment, code-summarization, fluency, language=java, pop=Judges) = 0.62 @ p4 l34-35 c2
  alpha(human-judgment, code-summarization, fluency, language=python, pop=Judges) = 0.56 @ p4 l35 c2
  alpha(human-judgment, code-summarization, content-adequacy, dataset=roy) ≈ 0.2 @ p3 l34-48 c2 -- the Roy et al. [33] dataset (6,253 evaluations by 226 developers of 2,292 summaries) was rejected as oracle for its weak agreement; the median of three raters is used instead

# ---- Side finding: humans prefer GPT-4's summaries to their own
characterize(perception(summary))
  rating(summary, content-adequacy, language=java, human-judged, generator=GPT4) = 4.68 vs generator=Human @ table6 p14 l12 p13 l15-27 c2 -- average median human score; human-written summaries get 2.97, "worse than most LLM-generated ones"; a side finding "that deserves further investigation"

# ---- Replication of prior work and a recommendation
replicate(accuracy(llm-judge, code-generation))
  accuracy(llm-judge, code-generation, language=python, GPT4) ≈ 56 % vs CodeJudge @ p16 l11-23 c1 -- "aligned" with CodeJudge's 57.00 % (APPS) and 54.56 % (BigCodeBench), Python benchmarks of complexity similar to CoderEval
recommend(adoption(llm-judge, code-summarization))
  adoption(llm-judge, code-summarization, GPT4) ? @ p15 l3-9 c1 -- "it seems reasonable to start considering the use of LLM as a judge in this context", given the low correlation of BLEU/ROUGE/METEOR with human judgment; complementarity with those metrics untested
