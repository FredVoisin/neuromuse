# `rmlp`: Elman, Jordan, or both

`rmlp` (`src/mlp.lisp`, subclass of `mlp`) is neuromuse's recurrent multi-layer perceptron. This
note first recorded (July 2026) that it was an Elman network, not a Jordan one, by reading the code
and by a memory test. Since December 12, 2026 it can be either, or both at once; Elman stays the
default. This note now shows how to tell them apart, structurally and by behaviour, and what each
can remember. Settings and design are described in [mlp-recurrents.md](mlp-recurrents.md) (in
French).

## The difference

Both architectures add a "context" vector to the input on the next time step, computed from the
previous time step's activity:

- **Elman network** (Elman 1990): the context is a copy of a **hidden** layer's activation.
- **Jordan network** (Jordan 1986): the context is a copy of the **output** layer's activation,
  often with a decay term, c ← μ·c + (1 − μ)·y. During training it may be the **target** instead
  of the output (teacher forcing).

They can be told apart without running anything: an Elman context has the size of the chosen hidden
layer, a Jordan context the size of the output.

## What the code does

The `recurrent-layer` slot says what is fed back: a hidden layer index (Elman, `0` by default), a
list of indices, `:sortie` (the output: Jordan), or a list mixing both, such as `(0 :sortie)`. The
context holds the designated hidden layers in layer order, then the output.

```lisp
(make-rmlp e 6 1 0 4)            ; Elman: hidden layer 0 (size 4) fed back
(make-rmlp j 6 1 :sortie 4)      ; Jordan: the output (size 1) fed back
(make-rmlp ej 6 1 (0 :sortie) 4) ; Elman + Jordan: 4 + 1 context values
```

In both `learn` and `run-mlp`, the network's `input` is concatenated with the context from the
previous step, `recurrent-layer-activation`. After the forward pass the new context is built by
`rmlp-nouveau-contexte`: the activations of the designated hidden layers, then the output — or the
target, when `forcage` is true and the step is a `learn` —, decayed by `amortissement` (μ, 0 by
default: a plain copy).

Training is standard backprop on the input + context vector, as in Elman's and Jordan's own
formulations, not backpropagation through time: the context is treated as extra input units for the
current step's weight update. Gradient checked against finite differences for an Elman + Jordan net
with two hidden layers (`tests/neuromuse.lisp`).

## Verifying it structurally

Build networks whose hidden layer and output have different sizes, run one step, and compare
lengths:

```lisp
(make-rmlp probe 6 1 0 4)         ; Elman, hidden layer 0 of size 4
(setf (learn-fact probe) 0.3
      (input probe) '(1 0 1 0 1 0)
      (goal probe) '(1))
(learn probe)
(length (recurrent-layer-activation probe))  ; => 4, the hidden layer, not the output (1)

(make-rmlp probej 6 1 :sortie 4)  ; Jordan
(setf (learn-fact probej) 0.3
      (input probej) '(1 0 1 0 1 0)
      (goal probej) '(1))
(learn probej)
(length (recurrent-layer-activation probej)) ; => 1, the output
```

## Verifying it behaviorally

Structure shows *what* is fed back, not what the network can do with it. Two small tasks, in
[examples/rmlp-elman-jordan.lisp](../examples/rmlp-elman-jordan.lisp) (a few seconds; one hidden
layer, learning rate 0.3, 5 random seeds):

- **Delayed copy**: given independent random bits, predict `target(t) = input(t-1)`. The current input
  says nothing about the target, so a network without memory stays at chance (50%). One input, one
  output, 4 hidden units; 40 passes over 400 bits, tested on 400 fresh bits.
- **Cycle**: constant input, targets `(1 0 0) (0 1 0) (0 0 1)` in a loop. After training (300 passes
  over 6 steps), the network plays 12 steps alone, from a zero context, on its own outputs; the score
  is the share of steps in the right phase. A network without memory always gives the same output:
  1/3. One input, 3 outputs, 6 hidden units.

| Network | Delayed copy, per seed | mean | Cycle, mean (per seed) |
|---|---|---|---|
| `mlp` (no memory) | 0.541 0.509 0.469 0.519 0.516 | 0.511 | 0.33 (all 0.33) |
| Elman (`0`) | 0.997 0.882 0.719 0.995 1.000 | **0.919** | 0.53 (0.50–0.67) |
| Jordan (`:sortie`) | 0.697 0.622 0.449 0.516 0.516 | 0.560 | 0.43 (0.42–0.50) |
| Jordan, forced | 0.539 0.509 0.449 0.519 0.516 | 0.506 | **1.00** (all 1.00) |
| Elman + Jordan (`(0 :sortie)`) | 0.687 0.877 0.734 0.965 0.902 | 0.833 | 0.55 (0.50–0.67) |
| Elman + Jordan, forced | 0.682 0.987 0.980 0.995 0.997 | **0.928** | **1.00** (all 1.00) |

Measured on December 12, 2026. The July 2026 version of this note gave 46.9% for the `mlp` and 90.0%
for the Elman `rmlp`, from a single run; the Elman score varies a lot between seeds (0.72 to 1.00).

What they show:

- **Elman remembers what it saw.** Its hidden activation at t − 1 depends on the input at t − 1, so the
  delayed copy is within reach.
- **Jordan remembers what it said.** Its context is its previous output, which training pushes towards
  the previous *target*, `input(t-2)`: the input it needs, `input(t-1)`, is not in it. Forced, the
  context is exactly `input(t-2)`, and the score falls to chance. Unforced, a little of the previous
  input leaks through the output, hence the weak 0.56.
- **The cycle is the other way round.** Each target follows from the previous one. A forced Jordan
  learns that mapping exactly, then replays the cycle alone on its own outputs, for every seed.
  Elman can only use hidden states that happen to tell the phases apart, since one-step backprop does
  not train them to; unforced Jordan learns on its own imprecise outputs.
- **Elman + Jordan, forced, does both**: 0.93 on the delayed copy, 1.00 on the cycle.

These are small tasks with one-step training; they show what each context can carry, not which
variant is better on real data.

## Conclusion

- `rmlp` is Elman by default: it feeds back a **hidden** layer's activation. With `:sortie` it feeds
  back the output (Jordan), with a list such as `(0 :sortie)` both; with `amortissement` the context
  decays, with `forcage` it gets the target during training. The default Elman is unchanged bit for
  bit by the December 2026 additions.
- Both kinds genuinely behave as recurrent networks, but they remember different things: Elman its
  inputs, Jordan its outputs. A plain `mlp` solves neither task.

## References

- Elman, J. L. (1990). Finding structure in time. *Cognitive Science*, 14(2), 179-211.
- Jordan, M. I. (1986). *Serial order: a parallel distributed processing approach*. ICS Report 8604,
  Institute for Cognitive Science, University of California, San Diego.
- Williams, R. J. and Zipser, D. (1989). A learning algorithm for continually running fully recurrent
  neural networks. *Neural Computation*, 1(2), 270-280.
