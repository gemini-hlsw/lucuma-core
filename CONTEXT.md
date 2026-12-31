# lucuma-core

Shared domain model for the Gemini Observatory Control System: targets, geometry, catalogs, and
guide-star and blind-offset star selection.

## Language

### Blind offset star selection

**Blind offset candidate**:
A Gaia star near the science target that could be used to acquire it when the target itself is
too faint to see. Every star returned by the search is a candidate, usable or not.
_Avoid_: blind offset star (that is the one the user picks), guide star

**Selection band**:
The photometric band an instrument's blind offset limits are expressed in (V for optical
instruments, H for infrared ones).
_Avoid_: instrument band, reference band

**Blind offset limits**:
An instrument's bright limit, faint limit, and optimal magnitude in its selection band.
Instruments without limits do not support blind offsets.
_Avoid_: magnitude range, constraints

**Optimal magnitude**:
The magnitude in the selection band at which a candidate is penalised least for brightness.
_Avoid_: target magnitude, ideal magnitude

**Rejected candidate**:
A candidate outside the instrument's limits or lacking a magnitude estimate in the selection
band. Rejected candidates are kept, flagged with a reason, and sorted after usable ones.
_Avoid_: unusable, filtered out, excluded

**Estimated magnitude**:
A magnitude in a non-Gaia band computed from Gaia G and the BP−RP colour with a published
transformation. Only valid inside the transformation's colour range. Indistinguishable from a
measured brightness once attached to a target.
_Avoid_: converted magnitude, synthetic magnitude, fake magnitude

**Candidate score**:
A unitless ranking combining distance from the science target and offset from the optimal
magnitude. Lower is better; it only orders candidates.
_Avoid_: quality, rank, weight

### Imaging offset patterns

**Offset Generator**:
What says where the telescope positions of an imaging observation are: nowhere but the base position, an explicit list, or positions computed from a shape (random over a square or a circle, spiral, uniform, fixed grid). It gives positions only; whether they are used on the object or on sky is the Offset Segment's business. When its positions run out it starts again from the first. An observation may hold several.
_Avoid_: generator (alone: sequence generators and calibration generation use the word too), offsets (alone: the positions, not what produces them), object generator, sky generator (a generator has no purpose of its own).

**Offset Segment**:
A number of positions taken from one Offset Generator, either as object or as sky, guided or not. By default the object is guided and the sky is not. It may set its own exposures per offset; otherwise the object takes the observation's and the sky takes one. Not the GNIRS contiguous segment of science at one central wavelength.
_Avoid_: segment (alone), sky count (the earlier, narrower field), step.

**All Segment**:
An Offset Segment with no count: it takes as many object positions as the filter's exposures need. Only an object segment may be one, a pattern has at most one, and it is then the pattern's only object segment.
_Avoid_: unlimited segment, remainder.

**Offset Pattern**:
The Offset Generators of an imaging observation together with the ordered Offset Segments that draw from them. It is what decides where and in which order the science exposures are taken. Without an All Segment it repeats in Offset Cycles; with one it runs a single time.
_Avoid_: offsets, dither pattern (one generator's shape, not the whole), sky bracket (one particular pattern: sky, object, sky).

**Offset Cycle**:
One pass over every Offset Segment of an Offset Pattern. Cycles repeat until each filter has its object exposures; an Offset Generator carries on from where the previous cycle left it. Sky exposures do not count towards what a filter requires.
_Avoid_: iteration, repeat, science cycle (the calibration term).

**Round-Up**:
Finishing every Offset Cycle and every position once started, even though that takes more object exposures than the filter requires. Off by default: the object exposures then stop as soon as the filter has enough, and the sky of the cycle in progress is still taken.
_Avoid_: complete cycles, padding, overshoot.
