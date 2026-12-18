

# ITAC Test Plan

The ITAC client is mostly read-only and testing depends on having a variety of science programs available. The software slices proposals into shards by site and partner and uses these as the basis for queue construction.

## Test Scenario Setup

- Create a test CFP.
- Create a new workspace via `itac2 init`.
- Update configuration files as necessary for the CFP in question.

## Queue Engine Tests

Gradually add proposals to the CFP, verifying that that the queue engine is making sensible decisions. Test proposals must have populated `tacFeedback` nodes.

We should start with the simplest proposals, then add proposals with new features that need close inspection. A suggested order:

  | Pass | Groups | Multi-Site | Multi-Partner |
  |:--:|:--:|:--:|:--:|
  | A    | - | - | - |
  | B    | Yes | - | - |
  | C    | - | Yes | - |
  | E    | - | - | Yes |
  | F    | Yes | Yes | Yes |

Some special cases to check:

- Multi-partner proposals with site affinity (dual-site with UH and US for example — all UH time should go to GN).
- Nonsidereal targets. Bucket time should be allocated at the middle of the semester.
- TOO targets. Bucket should be smeared out.

As part of this testing we should also:

- verify that error/warning messages are clear and actionable; and
- verify that updating proposals in GPP (disabling observations, changing targets, adjusting times, etc.) is a reasonable way to deal with necessary changes.

## Other Features

There are other minor features in ITAC that should be tested:

- Target duplication checks (should continue to work as before).
- Verify that the generated reports contain the necessary information, organized sensibly.
- Verify that the final step (advancing to Phase II) operates correctly, with emails delivered as expected.
