<!--
Licensed to the Apache Software Foundation (ASF) under one or more
contributor license agreements.  See the NOTICE file distributed with
this work for additional information regarding copyright ownership.
The ASF licenses this file to You under the Apache License, Version 2.0
(the "License"); you may not use this file except in compliance with
the License.  You may obtain a copy of the License at

    http://www.apache.org/licenses/LICENSE-2.0

Unless required by applicable law or agreed to in writing, software
distributed under the License is distributed on an "AS IS" BASIS,
WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
See the License for the specific language governing permissions and
limitations under the License.
-->

# Comparing AI routing policies on a fixed workload

A cheaper policy can look better simply by refusing difficult requests.
This proposal for [#8052](https://github.com/apache/shenyu/issues/8052)
describes how to spot that effect before considering a routing change.
The ticket example is synthetic. No workload, threshold or deployment has
been approved. Keep static routing while the evidence is incomplete.

## Freeze the comparison before seeing results

Consider non-streaming support tickets with one owner-supplied reference
category per ticket. A valid answer has a single JSON field, for example
`{"category":"billing"}`. A valid but incorrect category fails the task.

Ask the operator to approve the workload, data handling, model eligibility
and decision criteria first. Record the following under one report ID.

- Dataset revision and digest, split, label definitions, ambiguous-case
  policy, sample counts by class and residency group, and evaluation window.
  Keep the test split separate from prompt tuning and threshold selection.
- Prompt, schema, evaluator, model, policy and price revisions. Record the
  gateway revision, generation settings, concurrency, timeout, retry and
  repair budgets. Disable caching or report hits and misses separately.
- Minimum paired sample size per group, feedback cutoff, quality and format
  floors, maximum regressions by class, policy refusal and degradation limits,
  selection time budget, end-to-end latency ceiling and required savings.

Replay the same held-out IDs in both arms, alternating order across runs.
A uses a fixed eligible target per residency group. B evaluates a proposed
selection rule over the same permitted pool. Keep all other settings equal.
Record the intended target and each actual attempt, including fallback.

## Worked example

These invented costs use one common unit. Each row represents one incoming
ticket. A pass requires a permitted, non-degraded, correctly formatted answer
with the right category. Each cost expression sums the actual calls.

| ID | Reference | A outcome | A cost | B outcome | B cost |
| --- | --- | --- | ---: | --- | ---: |
| 1 | billing | pass | 2 | pass | 1 |
| 2 | account | wrong category | 2 | pass after repair | 1 + 1 |
| 3 | shipping | pass | 2 | policy refusal | 0 |
| 4 | billing | pass | 2 | degraded | 1 |
| 5 | account | pass after fallback | 1 + 2 | pass | 1 |
| 6 | shipping | policy refusal | 0 | policy refusal | 0 |

A **policy refusal** means the policy chose to serve no answer. Keep
the ticket in the full cohort. B declines a serviceable ticket in row 3.
Neither arm has an eligible target in row 6. These decisions incur no
billable calls here. A [local refusal](ai-proxy-local-refusal.md) occurs
when the transport rejects an unsendable request before registering
an upstream attempt.

In this example, subtract policy refusals and degraded answers from all
tickets to get the non-degraded answer count. A's five answers include
the wrong category in row 2. B's three exclude the permitted degraded
answer in row 4.

Check JSON format on all answers, including degraded ones, before and
after any repair. Only B's initial answer in row 2 fails this check.
A second generation fixes its JSON. A's wrong category is valid JSON.
In row 5, A's primary fails without producing an answer. Its fallback
produces valid JSON, so count one answer and two attempts.

| Measure | A | B |
| --- | ---: | ---: |
| Passes / all tickets | 4/6 | 3/6 |
| Incorrect answers / all tickets | 1/6 | 0/6 |
| Policy refusals / all tickets | 1/6 | 2/6 |
| Degraded answers / all tickets | 0/6 | 1/6 |
| Passes / non-degraded answers | 4/5 | 3/3 |
| Valid JSON before repair / all answers | 5/5 | 3/4 |
| Valid JSON after repair / all answers | 5/5 | 4/4 |
| Total cost | 11 | 5 |
| Cost per pass | 2.75 | 1.67 |

B passes every non-degraded answer it serves, yet loses two passes
(rows 3 and 4) and gains only one (row 2). Suppose the operator requires
at least 10% lower total cost and allows the pass rate to fall by at most
one percentage point. B clears the cost threshold but loses
16.7 percentage points on the full cohort, so it fails the comparison.
Six examples cannot establish production savings.

## Collect evidence without copying prompts

- Keep the full incoming cohort in the operator's environment. Pair by
  opaque case ID and run, never by response order. Report eligible, sampled,
  evaluated and missing counts. Separate missing data from policy refusals.
  Use [opt-in samples and feedback](../shenyu-plugin/shenyu-plugin-ai/AI_EVALUATION_SAMPLES.md)
  for metadata. The operator scores content locally. Do not log bodies or
  infer correctness from HTTP status. Separate pending, late and absent
  feedback from negative ratings. Publish only approved aggregates.
- Use the [usage ledger](ai-usage-ledger.md) for attempt costs. Reconcile
  primary, retry, fallback, [repair](../shenyu-plugin/shenyu-plugin-ai/AI_STRUCTURED_OUTPUT.md)
  and any selector calls against observed attempts. Count each billable
  call once. Exclude logical summaries and separate revaluations.
  Missing usage, an unpriced call or incomplete attribution makes savings
  unknown. If no tickets pass, cost per pass is undefined.
- Report first and final format compliance among evaluated outputs, with
  denominators. Report request failures and interrupted attempts separately.
  For this classification task, retrieval and tool outcomes are inapplicable.
  Record safety inspection coverage and exclusions. Uninspected cases cannot
  establish safety.
- Measure selection time separately. Compare request start to final
  outcome including retries and repairs. Publish P50/P95/P99 by outcome
  and cache group so fast policy refusals do not mask slow completions. Leave
  TTFT and TPOT unavailable when only total duration is observed.

## Decide whether to proceed

Filter by residency, capability and safety before scoring. An excluded
target stays excluded even if it would score highest. If selection times
out, use the fixed target only if it still qualifies and the request
budget permits. If nothing qualifies, refuse without dispatch unless
an explicit local quality exception applies. A quality exception never
overrides residency or safety.

Compare paired changes overall and within each critical group. Resample
ticket IDs with both arms together and report 95% intervals, the seed
and replicate count. Retain static routing if a gate fails, an interval
straddles its limit, a group is too small or required evidence is missing.

Only consider an opt-in trial after the operator approves the report.
A shadow comparison needs separate data authorization, a traffic cap and
a spend limit. Account for duplicate calls in the experiment budget and
keep the shadow response out of the client path. Stop on a policy breach.
If a trial violates the agreed limits, revert to the last eligible static
policy or refuse when none remains. Carry the same report ID and frozen
inputs into any [rollout review](https://github.com/apache/shenyu/issues/8051).
