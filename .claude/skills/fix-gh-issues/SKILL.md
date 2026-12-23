---
name: fix-gh-issues
description: Go through and fix current issues on Github.
---

1. If the user specifies an issue number, perform these steps on that one issue. Otherwise, go through the issue tracker on Github and identify all current bugs to be fixed. These are issues that marked with the "Bug" type. Any bugs that are marked with the labels "investigation" or "blocked" are bugs that are awaiting user input and should be removed from configuration.
2. Clean (`npm run clean`) and reinstall dependencies (`npm install`) to ensure that the build environment is operational.
3. For each bug spawn a subagent to do the following:
    + Create a new branch labeled with the issue number and a short description of the issue (the title of the issue is sufficient if short enough) and perform your subsequent work in a new worktree within `.claude/` with the same name as this branch.
    + Retrieve the Github issue description and comments for context. Formulate your own summary of the issue. Prompt the user if the problem is not clear or requires clarification.
    + Attempt to reproduce the issue. If you cannot reproduce the issue, prompt the user for additional information or to verify that the issue is non-reproducible. If the issue is marked non-reproducible, close the issue on Github accordingly.
    + Add a regression test to the regression suite (`test/regressions`) that captures the issue you observed. The regression test should fail initially, and your future implementation work should cause it to pass.
    + Investigate, diagnose, and create a plan to fix the bug.
    + If your proposed fix requires substantial design changes, e.g., a new data structure or a restructuring of an API, prompt the user for approval and/or suggestions.
    + All fixes for issues must not cause any regressions in validation (`npm run validate`). If a regression occurs that cannot be resolved, prompt the user about how they would like to proceed.
4. Inspect the individual plans for each bug and determine an overall implementation plan that minimizes potential conflicts between fixes while maximizing the potential for work with parallel subagents.
5. STOP - approval gate. Write the complete implementation plan---consolidated versions of each individual issue's plan and the overall implementation plan for combining PRs to `.claude/sweep-plan.md`. For each individual issue plan, give a summary of the issue, summary of your proposed fix, list of the files affected, and a summary of the planned changes to each file. Then ask the user to review the plan with the `agent-plan-review` skill, without entering plan mode, and wait. If that skill is not available, call EnterPlanMode before writing the plan and ExitPlanMode after. Proceed to the next step only after the user accepts the plan. Answers to questions, whether from AskUserQuestion or in the review, are never approval on their own. If the user asks for changes, revise the plan file and ask for its review again in the same way.
6. Execute the approved (potentially modified) plan, spawning subagents as needed, indicated by the plan.
7. For each issue that you fix:
    + If the fix changes what a user can observe in the app, add one line to the patch notes (`patch-notes.md`) describing it, under the `# next` heading -- creating that heading if it is not there yet. See the Patch notes section of `CLAUDE.md.
        - The line should be a single sentence, summarizing the fix, written in terms of what the user will notice rather than the implementation.
        - If a fix has no user-facing effect, then do not add a line to the patch notes. But make sure to note in the pull request the fix is not user-facing.
    + Spawn a sub-agent to perform an independent code review of your fix, make relevant changes, and validate your build (`npm run validate`) once you are done. Prompt the user if any fixes as a result of the code review result in significant changes to code that you did not implement.
    + Once completed and verified, ask the user to review the change, with the `agent-code-review` skill if it is available. Approval of one issue's change does not carry over to another's.
    + Once the user approves the change, file a pull request for it on Github.
8. The user's approval of a change also approves merging its pull request. Once every CI check has passed, merge it without asking again. If a job hangs or fails while setting up, rerun it. Otherwise:
    + If CI finds a real failure, fix it.
    + If the code has changed since the user approved it, even to fix CI or a merge conflict, do not merge it on the old approval. Ask the user for a follow-up review, with the `agent-code-review` skill if it is available rather than in chat. Show what changed since they approved it, and say why. Approval of that review covers the merge in the same way.
    + If someone has asked for changes, or left a question unanswered, on the pull request, stop and ask the user.
9. After all fixes have been completed, present the user with a final report summarizing the changes made as a result of fixing each issue, and the pull request for each issue and whether it was merged.
10. Finally, once the user says that you are done, please clean up all auxiliary data from this work including worktrees, local branches, and the `.claude/sweep-plan*` files (the plan, its questions and its review).
