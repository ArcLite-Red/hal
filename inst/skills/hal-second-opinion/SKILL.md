---
name: hal-second-opinion
description: >
  Use when the user wants a second opinion from a different model on an
  answer, plan, piece of R code, model output or analysis: "get a second
  opinion", "check this with another model", "what would Copilot or Claude
  say", "sanity-check this", "am I missing something". Uses the hal R package
  in the user's R session to ask GitHub Copilot or Claude Code, then compares
  that answer with yours. Not for questions you can answer and verify
  yourself, and not for handing a task to hal's own agent (that is hal::hal()).
metadata:
  package: hal
---

# hal second opinion

Ask another model, through the hal R package, about the thing in question,
then tell the user where it agrees with you, where it does not, and which is
right.

## Steps

1. **Check that hal can answer.** Run `hal::hal_status()` in the R session.
   If it reports a next step, tell the user what it says and stop: setting up
   a backend installs software and signs in, which is the user's call.
2. **Write one self-contained question.** The other model sees only what you
   send. Include the code, the output or a description of the data, and the
   question. Ask it independently first, without your own answer, so it is
   not anchored on yours.
3. **Ask with `hal::hal_ask()`.** For an R object, pipe it in so hal attaches
   a description of it; for a plain question, call it with the text. The two
   modes return different things: see `?hal::hal_ask`. It runs in a separate
   hal session, so it does not touch the user's `hal()` conversation.
4. **Say which model answered.** `hal::hal_status()` reports the backend and
   model. To ask a particular model, see `?hal::hal_models` and
   `?hal::hal_configure`.
5. **Compare and report.** Lead with the verdict: agree, disagree, or partly.
   For each disagreement, check it against the code, the data or the
   documentation, and say which answer holds and why. Quote the other
   model's key point rather than paraphrasing it into agreement.

## What this does not decide

The second model is evidence, not an arbiter. Two models agreeing is not
proof, and the second model can be the wrong one. Settle a disagreement by
checking the source, not by counting votes.

## What is sent

`hal::hal_ask()` sends the question, and a description of any piped object
(character data in full), to the backend hal is using. Do not include
credentials or data the user has not agreed to share with that backend.
hal's credential scan catches only known key formats; its limits are on
`?hal::hal_configure`.
