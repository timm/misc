### Starting Point: Prototype Skill Review

- Reviewed a post-Copenhagen prototype called “trace central claims”
  - Goal: identify central evidence-bearing claims in a paper and draft a first-pass claim-support trace
  - Scope: paper-side only, no explicit evidence linking yet
  - Acknowledged as a rough first pass

### Claim Representation and Structure

- Open question: does the claim need an intermediate representation, or is natural language sufficient?
  - Agreed: snippets from the paper, summarized if the author is unclear, are acceptable for now
- Key insight: to link a claim to evidence, need to identify what the claim is _about_
  - Constructs are the right unit: e.g. “seniority” and “coding frequency” for a claim about senior developers coding less
  - Construct identification is non-trivial; many papers have textured, ambiguous claims

### Units of Analysis vs. Observation

- Claims in papers typically operate at the unit of analysis level (higher abstraction)
- Artifacts (data) operate at the unit of observation level
  - Example: claim about developers, but data is commits; need to bridge the two
- This gap between claim constructs and artifact measurements is a core linking challenge

### Four-Level Hierarchy of Claim Precision

Proposed a maturity model for claim-evidence conceptualization:

1. **Level 1:** Raw snippet from the paper identified as a core claim (results/contribution-focused)
2. **Level 2:** Claim decomposed into units of analysis and major constructs; artifact mapped to units of observation
3. **Level 3:** Causal links between constructs explicitly identified (not a full graph, just the relevant links)
4. **Level 4:** Full causal graph embedding all links into a theory

- Level 2 or 3 is the most fruitful starting point
- Level 4 has been attempted for years and remains too hard with current state of the art
- Causal graph remains the long-term vision to scale down from

### Naming and Next Steps

- Need a good name for the hierarchy: “claim precision maturity level” proposed as a candidate
  - “Level of detail maturity” also floated; neither finalized
- Discussion paused to move to a diagram/picture