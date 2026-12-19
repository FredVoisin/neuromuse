# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project overview

neuromuse is a Common Lisp library of artificial neural network architectures (perceptron, MLP,
recurrent MLP, self-organizing maps, recurrent oscillatory SOM) built since 1999-2000 for real-time,
network-controlled computer music and generative art. It targets SBCL today; historically it also ran
on Macintosh Common Lisp (MCL/OpenMCL), Lispworks, and CMUCL, and reader conditionals (`#+sbcl`,
`#+mcl`, `#+cmu`, ...) throughout the code still branch on this. There is no CI or automated test
harness — this is a "load the system into a Lisp image and interact at the REPL" project.

All library code lives in the `:neuromuse` package (`(in-package :neuromuse)` at the top of every file
under `src/`) and is loaded as an ASDF system, not via ad hoc `load` calls. The one exception is
`src/gui.lisp`, the optional Ltk window, which defines its own `:neuromuse-gui` package (`:use`ing
`:cl` and `:neuromuse`) because it needs `ltk:` symbols and ships as a separate system — see
"Visualisation (Ltk)" below.

## Running the code

Load the system via ASDF from an SBCL REPL started in this directory (or with this directory on
`asdf:*central-registry*`):

```lisp
(push #P"./" asdf:*central-registry*)   ; only if this directory isn't already findable by ASDF
(asdf:load-system :neuromuse)
(in-package :neuromuse)
```

`neuromuse.asd` defines the `neuromuse` system, depends on `:sb-bsd-sockets`, and loads `src/` files in
this order: `neuromuse` (package definition), `neuromuse-main` (core classes/generics), `misc` (generic
Lisp/wire-format utilities), `maths` (transfer functions, matrix/vector algebra, SOM topology math —
depends on `make-listarray` from `misc`, hence loading after it), `information` (pure information theory:
information dynamics and per-layer state measures, see below), `mlp`, `perceptron`, `hopfield`,
`auto-assoc`, `som`, `rosom`, `rsom`, `read-write`, `udp` (the actual `.asd` also has
`utils`, `transformer`, `cnn`, `esn`, `midi`, `agent`, `bruit`, `observateur`, `info`, `osc` — check `neuromuse.asd` itself for the exact current list). Load order matters — later files depend on
classes/functions (e.g. `ANN`, `make-new-symbol`, matrix helpers) defined earlier. `maths.lisp` and
`misc.lisp` used to be one file, `maths&misc.lisp`; split along the line the old name already implied
(numerical/matrix code vs. generic utilities), with the duplicate `make-new-symbol` definition (also in
`neuromuse-main.lisp`) dropped rather than carried into either half. `src/perceptron.lisp` is part of
the `:components` list, loaded right after `mlp`; the upstream "unfinished ?, see mlp" comment is about
the class being superseded, not about the build. `src/hopfield.lisp`/`src/auto-assoc.lisp` only need
`ann`/`learn`/`binary`/`widrow-hoff`/`logistic` (all defined by `maths`), so their exact position
between `perceptron` and `som` is cosmetic, not load-bearing. `src/read-write.lisp` loads after
`mlp`/`som`/`rosom` (its `save` and `activation-state` methods specialize on those classes, so they must
already exist) and before `udp.lisp` (see the
`do-symbols` export-sweep note further down — it has to precede `udp.lisp` in `:components` for the same
reason any
new top-level file does).

Run the test suite with:

```lisp
(push #P"./" asdf:*central-registry*)
(asdf:test-system :neuromuse)
```

`tests/neuromuse.lisp` is a `prove`-based suite (package `neuromuse-test`, `:use`s `:neuromuse` and
`:prove`) covering the math/transfer-function layer, matrix/vector algebra, SOM topology helpers, MLP
construction/shape, one deterministic MLP-training-reduces-error check (fixed `*random-state*` seed, so
it's not flaky), rmlp construction, som/rosom construction+activation+winner-finding, and som's
distance options (`'euclidian` default vs `'neuromuse-distance`) and `learn` (normalized
neighbourhood width, zero-error case, grid metrics and topologies — torus, hexagonal grid —, cosine), and the
associative memories (Dec. 2026: `hopfield-creux` small-world wiring, perceptron-rule capacity and noise correction,
directed edges; `hopfield-moderne` capacity; `hopfield-sequence` replay; `hopfield-boltzmann` at T = 0 and T = 2,
`energie`; `hopfield-continu` fixed points and completion; som STDP (rule against exp(-dt/tau), additive rule and clipping, order discrimination, save; integrate-and-fire response); Dec. 2026: `lenet` geometry, finite-difference gradient
checks, gesture recognition, save/reload, and `neocognitron` shift invariance). It's wired up
via a second system, `neuromuse-test`, defined at the bottom of `neuromuse.asd`
(`:depends-on (:neuromuse :prove)`, loads `tests/neuromuse.lisp`) and referenced from `neuromuse`'s
`:in-order-to ((test-op (test-op "neuromuse-test")))`. Requires Quicklisp for `:prove`.

Beyond the test suite, "testing" in practice also means running the scripts in `examples/` at the REPL
(e.g. `(load "examples/mlp-test.lisp")` after loading the system trains an MLP on XOR and prints
predictions) or evaluating the commented-out example forms left at the bottom of `src/som.lisp` and
`src/rosom.lisp`, and checking output/behavior by hand.

## Architecture

### Class hierarchy

All network types inherit from the base `ANN` class (`src/neuromuse-main.lisp`), which holds shared
state: `net` (the actual weights/topology), `input`/`output`, `epoch`, `learn-fact`, `history-error`,
`noise` / `temperature` (chance on the outputs vs. on the synaptic weights, doc/temperature.md — see `noise` in
`maths.lisp`), UDP-related fields (`udplist`, `iplist`, `daemons`, `superdaemon`, `attention`,
`latence`), and bookkeeping (`creation-date`, `history`, `verbose`).

- `neuron` (`src/neuromuse-main.lisp`) — a single unit with its own `net` (list of `(neuron weight
  last-activation)` triples), `fun` (activation function + args), `slope`, `bias`, `noise`, `temperature`. Used as the
  node type inside SOM/ROSOM nets.
- `perceptron` (`src/perceptron.lisp`, subclass of `ANN`) — simple single-layer net; marked "unfinished"
  in a comment, superseded by MLP. Loaded by the `.asd` after `mlp`. Its one-step training method is
  `learn`, same name and "returns only itself" convention as every other architecture's — renamed from
  `learn-perceptron`, which took the stimulus/goal as `:in`/`:goal` keywords rather than reading
  `(input self)`/`(goal self)` and returned an error count rather than `self`; `train-perceptron`'s
  own multi-epoch loop (unrenamed — it's the driver, not the one-step primitive, same role as
  `train-pinson-som`) now does the `setf` itself before each call, and reads that former return value
  off `(current-error self)` instead.
  Since Dec. 2026 the class has a `regle` slot (and `make-perceptron :regle`): `:rosenblatt` (default, the 1999
  Widrow-Hoff rule on the thresholded output: only wrong outputs are corrected) or `:calcraft` (the margin perceptron
  of Calcraft, Adams & Davey 2009, the rule of `hopfield-creux`: targets as +-1, every output whose field h_j has
  h_j T_j < `marge` (10 by default) is corrected even if right, step T_j x_i / k, `learn-fact` unused,
  `current-error` = outputs out of margin). Measured: same training targets reached, far more robust to input noise
  (10 random patterns, 40 inputs, 5 % noise: 0.998 correct vs 0.69).
- `hopfield` (`src/hopfield.lisp`) and `auto-assoc` (`src/auto-assoc.lisp`), both subclasses of
  `memoire-associative` (defined at the top of `src/hopfield.lisp`, Dec. 2026: shared slots `in-size`/`net`/
  `previous`/`learning-rule`, `print-object`, `check-shape`, `edges`, `learn-motifs`, one `write-dot`, and the GUI
  window, which now opens for every Hopfield too; see doc/memoires-associatives.md) — both ported from `legacy/neuromuse-2001-concert/"ANN 1.4.lisp"` (MCL, 2001), class names
  unchanged from there. `net` for either is a plain CL `in-size x in-size` 2D array (not a list like
  mlp/perceptron, nor `neuron` instances like som/rosom) of symmetric synaptic weights,
  `(aref net i j)` always equal to `(aref net j i)`. `hopfield` is a classic associative memory: `learn`
  reinforces each synapse by Hebbian coincidence between cells `i`/`j` of `(input self)`; `run-hopfield`
  recalls by thresholding (`binary`, `maths.lisp`) the weighted sum for each cell, so presenting a
  noisy/partial pattern tends to settle on the closest trained one — within capacity (~0.138 x in-size
  patterns for random ones, the standard Hopfield limit, less for correlated ones). `auto-assoc` learns
  by Widrow-Hoff instead (same rule as `perceptron`, reusing `widrow-hoff`/`logistic` from
  `maths.lisp`) to reproduce/associate `(input self)` to itself — the file is named `auto-assoc.lisp`
  for what it is now usually called (a single-layer linear auto-encoder, no bottleneck), but the class
  keeps its original, more exact 2001 name. `hopfield`'s `learn` originally divided the *entire*
  existing weight by `in-size` on every call, not just the new contribution — a bug carried over from
  2001, since fixed: only the new contribution is normalized by `in-size` now, same as the standard
  Hebbian rule, before being *added* to the existing weight. The old scaling compounded across repeated
  training and measurably hurt recall well before the standard capacity limit should bite (5 random
  patterns on 100 cells: only 1 recalled exactly before the fix, 5/5 after — right at the ~0.138 x
  in-size capacity limit itself, recall still degrades sharply, which is expected Hopfield behaviour,
  not a bug). `auto-assoc`'s `learn`/`run-auto-assoc` originally indexed with `(elt input i)` inside
  their loop over `j` instead of `(elt input j)` — another 2001 bug, since fixed: each cell's
  activation is now the proper weighted sum over the whole input, `sum_j net[i][j] * input[j]`, not
  `input[i]` times a sum that didn't depend on the rest of the input. Confirmed by testing: trained on
  a few bipolar patterns, `run-auto-assoc` now recalls each one almost exactly (`tanh` output close to
  ±1 matching the pattern), and completes a partial cue (one bit zeroed out) back to the full trained
  pattern — proper auto-associative pattern completion, which the pre-fix version could not do.
  `run-auto-assoc`/`run-hopfield` are both renamed from 2001 (`run-aa`/a `run-hopfield` `defun`, not a
  method) to match `run-mlp`/`run-perceptron`'s convention; `run-aa` itself no longer exists anywhere
  in the codebase. `auto-assoc` now has a `gui-snapshot` method and its own `neuromuse-gui` window (see
  "Visualisation (Ltk)" below) — real performance history, not a toy: see
  [doc/auto-assoc-exemples.md](../doc/auto-assoc-exemples.md) for the 2001 use of a 180-cell
  `auto-assoc` (`ecarl180`) to analyze a dancer's movement live on stage, fed over MIDI from
  [LabanOnLisp](https://github.com/FredVoisin/LabanOnLisp), the reconstruction-distance signal that
  produced being exactly what the new viewer's curve plots today. `hopfield` and its variants share `auto-assoc`'s viewer (through `memoire-associative`).
  `hopfield-creux` (`src/hopfield.lisp`, subclass of `hopfield`, Dec. 2026) follows Calcraft,
  Adams & Davey 2009 (*Connectionist Models of Behaviour and Cognition II*, p. 103): the **perceptron rule** instead of
  Hebb (`learn` corrects the incoming weights of each cell whose local field is on the wrong side of `seuil`, T = 10,
  at rate 1/k; `learn-motifs` repeats until all fields are correct) and an optional sparse **small-world**
  connectivity, `connexions` (`connexions-petit-monde`: cells on a square grid placed by `2d`/`d2`, the `voisins`
  window of radius `voisinage` on a torus, then a fraction `rebranchement` rewired at random). `connexions[j][i]` = 1
  when j feeds i; weights are no longer symmetric, absent ones stay 0 (`init-hopfield-net`), so the inherited
  `run-hopfield` is reused, on the input mapped to +-1 like in `learn`; `rappeler` iterates it to a fixed point;
  `edges` lists directed arcs. Tested: 20 random patterns on 100 cells all stable and corrected (Hebb fails from
  ~0.138 N). `make-hopfield` takes `:class` and initargs to build it. Three more subclasses, same file: `hopfield-moderne` (dense associative memory,
  Krotov & Hopfield 2016 / Ramsauer et al. 2021: `learn` keeps the patterns as +-1 lists in `motifs`, recall is
  `sign(Xt softmax(beta X xi))`, an attention layer over the stored patterns, reusing `softmax`/`dot-product`; 300
  patterns on 100 cells recalled exactly from 20 % noise), `hopfield-sequence` (subclass of `hopfield-creux`:
  asymmetric Hebb, `net[j][i] += xi_i(t) xi_j(t-1)/k`, Sompolinsky & Kanter 1986; `apprendre-suite`, `rejouer`),
  `hopfield-boltzmann` (inherited Hebb `learn`, stochastic asynchronous Glauber recall, Boltzmann temperature `noise`, through
  `boltzmann`; `echantillonner` with an optional annealing schedule, `:bruits`). `rappeler` (iterate to a fixed point) and
  `energie` are defined on `hopfield` itself. `run-hopfield` (on `hopfield`, inherited by `hopfield-creux` and
  `hopfield-sequence`) coerces its input to a vector first (Dec. 12, 2026): it read a list with `elt` in its double
  loop, and `hopfield-creux` passes the list from `bipolaire`, so recall was cubic in the cell count (11 min to replay
  1052 cells); same sums in the same order (j from n-1 down to 0, like the old `(apply #'+ temp)`), bit for bit. `hopfield-continu` (Hopfield 1984, graded 0..1 outputs through `logistic` of slope
  `gain`, Euler dynamics `v += pas-temps (-v + g(W v + b))` to a fixed point): patterns are learnt as fixed points
  by a delta rule, the same `learning-rule` slot and `(w ti oi xj l)` signature as `auto-assoc` (default
  `widrow-hoff`), zero diagonal, learnt biases; `symetrique` (default nil) symmetrizes W after each step -- measured:
  symmetrized, patterns become unstable approximate fixed points; non-symmetric, exact attracting ones. 3 patterns on 30
  cells: noise 0.12 -> 0.004, one third masked completed; at 6 patterns on 30 the basins vanish. `learn-motifs` is
  defined on `hopfield` (repeat until the net stops changing, or `passes`).
  Neither class has a `save` or `activation-state` method (no file saving, no `trace-activation`
  support) — not ported, since nothing asked for it and both would need real design decisions (a 2D
  array doesn't serialize or trace the way `som`'s neuron list or `mlp`'s weight-matrix list do). The
  2001 file's own `vector-difference`/`vector-addition`/`vector-*` helpers were duplicated between its
  Hopfield and auto-associative sections and never actually called by either's `learn`/`run` — not
  ported; `substract-2-vectors`/`add-two-vectors`/`multiply-2-vectors` (`maths.lisp`) already cover the
  same role if ever needed. Its MCL-specific `view-aa-activation` window and hardcoded-53x11-grid `see`
  printer weren't ported either, for the same reason `src/gui.lisp` doesn't yet have a view for these
  two classes — an actual port would mean designing one, not transcribing QuickDraw calls.
- `mlp` (`src/mlp.lisp`, subclass of `ANN`) — multi-layer perceptron. `net` is a
  list of weight matrices (one per layer transition), each matrix a list-of-lists. `hidden-fun`/
  `out-fun` are activation functions (default `logistic`). Has `learn` (one step; renamed from
  `backpropagate` — dropped its `&optional in` override, so it always trains on `(input mlp)`, the
  same way every other architecture's `learn` reads straight off the instance; a commented-out `learn`
  method shelved years earlier for unrelated reasons, in the "oldies" block near the end of
  `mlp.lisp`, happens to share the name now — see the note right above that block) and `clear` methods
  in `mlp.lisp` itself; its `save` method (replacing the old `nnsave`) moved to `src/read-write.lisp`
  alongside the `neuron`/`list`/`t` `save` methods it used to sit next to in `neuromuse-main.lisp` — see
  "Reading and writing a network to a file (read-write.lisp)" below.
- `rmlp` (`src/mlp.lisp`, subclass of `mlp`) — recurrent MLP (Elman style): one hidden layer's
  activation feeds back into the input on the next step via `recurrent-layer-activation`. Since Dec. 2026
  `recurrent-layer` may also be a list of hidden-layer indices: their activations are concatenated as the memory
  (`couche-recurrente-p`, `rmlp-taille-memoire`); `make-rMLP` accepts an index or a list, e.g.
  `(make-rMLP r 4 2 (0 1) 12 12)`.
  Since Dec. 12, 2026 (doc/mlp-recurrents.md): `recurrent-layer` may be or contain `:sortie` — Jordan (output fed
  back) or Elman + Jordan, e.g. `(make-rMLP r 4 2 (0 :sortie) 12)`; context = designated hidden layers in layer
  order, then the output (`rmlp-taille-memoire` takes the out size, `sortie-recurrente-p`, `rmlp-nouveau-contexte`).
  Slots `amortissement` (mu: c <- mu c + (1 - mu) a, default 0 = plain copy), `forcage` (teacher forcing: in `learn`
  the output part of the context gets `goal`) and `bruit-forcage` (Gaussian noise on it, `tirage-normal`). `learn`
  sets `meme-pas` and keeps `contexte-utilise`: a `run-mlp` right after `learn`, with no new `(setf input)` (an
  `:after` method clears the flag), recomputes that step with the same context instead of advancing the memory a
  second time. `run-mlp :in x` now appends the context to x (x used to replace input and context, silently
  ignoring the context weights). Default Elman checked bit for bit against the previous code; `clear` now sizes the
  context with `rmlp-taille-memoire` (it failed on a list). `save` on an mlp now writes the instance's class and
  skips slots without an initarg (`slot-avec-initarg-p`): a saved `rmlp` used to reload as `mlp` and fail on its
  initargs. Measured memory tasks (Elman remembers inputs, Jordan outputs; forced Jordan replays a cycle):
  `examples/rmlp-elman-jordan.lisp`, table in doc/rmlp-elman-vs-jordan.md and doc/mlp-recurrents.md section 4.
- `transformer` (`src/transformer.lisp`, subclass of `ANN`) — a small decoder (Vaswani et al. 2017): causal
  multi-head self-attention, pre-layer normalization, residual connections, sinusoidal positional encoding added to
  the input, one or more layers; `net` in lists of lists, built by `make-transformer`, trained by `backpropagate`/
  `learn`/`train-transformer` on sequences (`goal` one frame per position), `run-transformer` puts every position's
  output in `outputs` and the last one in `output`; `push-input` slides a window of `window` frames for real-time use
  (UDP/OSC servers, see below); `generate`, `save`, `write-dot` (also of the attention, `transformer-attention-dot-
  source`).
- `lenet` and `neocognitron` (`src/cnn.lisp`, Dec. 2026, loaded right after `transformer`) — sibling subclasses of
  `cnn` (itself a subclass of `ANN`; named `reseau-convolutif`, with the backprop class named `cnn`, until Fred renamed
  them the same day), which holds what they share: the `carte` struct (feature map:
  `forme` `(n)` or `(h w)`, a vector of channel lists), window geometry (`plan-fenetres`: `:causal`, `:same`,
  `:valid` padding, dilation, stride; in 2D `:causal` only on the first axis), `dimension` 1 (a list of frames of
  `in-size` channels, as for the transformer) or 2 (a grid of rows, cells a number or a channel list), `push-input`
  (sliding `window`), `save`, `clear`. The architecture is data, the `couches` slot, a list of readable modules a GP
  can generate and mutate: `lenet` `(:conv filtres noyau &key dilatation pas remplissage fonction)`, `(:pool taille
  &key pas mode)`, `(:global &key mode)`; `neocognitron` `(:s plans noyau &key r q colonne dilatation pas
  remplissage)`, `(:c noyau &key pas alpha remplissage)`. `make-instance` with `:couches` builds the weights itself
  (like `som`; `make-lenet`/`make-neocognitron` are the usual macros), `net` stays nested lists of numbers, nil for a
  layer without learnt weights. GP helpers: `formes-couches` (pure; nil for an impossible architecture),
  `forme-sortie`, `nombre-poids`, `signature-poids` (weight shapes only), `transferer-poids` (copies layers of same
  rank and shape). `lenet` (LeCun's family; LeNet-5 is one choice of `couches`): a conv layer is an MLP weight matrix (`filtres x (noyau volume x channels + 1)`) applied to
  every window, backprop with `matrix-vector`/`retropropagate-signal`/`transfer-signal-error`/`accumulate-weights`
  (whose sum over positions *is* the weight sharing); an output 1x1 conv (`out-fun`) is appended, plus a global mean
  when `sortie` is `:sequence` (one output per input, vs `:position`, one per position); `run-lenet`, `backpropagate`,
  `learn` (returns self), `train-lenet`; gradient checked against finite differences (1D/2D, max/mean pooling,
  stride, relu: relative error ~1e-9). `neocognitron`: Fukushima 1980, unsupervised; S cells `r phi[(1 + a.x)/(1 +
  r/(1+r) b v) - 1]`, V cell `v = sqrt(sum c x^2)`, C cells `psi = phi/(alpha + phi)` over Gaussian fixed weights
  (`poids-gaussiens`, via `gaussian-hat`); `learn` reinforces each plane at its representative (`a += q c x`, `b += q
  v`, times `learn-fact`, default 1.0): the plane's strongest cell, only if it is also the strongest of its
  hypercolumn (all planes, `colonne` positions around, default 1) — the first version took the plane's best cell
  among positions where it won its column, and nearly every plane got reinforced by every pattern, became generalist
  and was silenced by its own inhibition; `output` = max of each last-layer plane, so `etat-symbolique` gives the
  category; `train-neocognitron` pushes into `history-error` the number of patterns whose category changed. Measured
  (`make-neocognitron` docstring): 4 strokes on a 9x9 grid learnt at one position, recognized at 36 shifts in 99 %
  of cases over 6 seeds; in 1D (melodic contours) results depend on the seed (stride aliasing, merged categories).
  Local names in this file must not clash with `prove` (an `flet` named `plan` and a variable `ok` did, through the
  `udp.lisp` export sweep). Not done: UDP/OSC servers (better one class shared with the transformer than
  copies), GUI view, the supervised neocognitron (Fukushima 1983).
- `agent` (`src/agent.lisp`, Dec. 2026) — **not** a subclass of `ANN`: a standalone class that embeds ANNs and
  propagates its settings to them. It re-declares the ANN slots it needs under the same accessors (`name`, `input`,
  `output`, `noise`, `temperature`, `learn-fact`, `verbose`, `superdaemon`, `daemons`, `latence`, `history`), so the same
  generic functions, `osc-control` and the OSC control server (`osc-control-server` is now specialized on `t`) work
  on agents and networks alike. One class, several modes: `make-agent :mode m ...` picks the subclass registered
  with `definir-mode-agent` (`*modes-agent*`; no mode = a plain `agent`), `mode-agent` returns it; modes live
  where their class is defined (in this repository, only `:observateur`, `src/observateur.lisp`). A mode is a way
  of acting (playing, listening); an agent built without `:name` takes `(nom-par-defaut agent)` (`AGENT`,
  `OBSERVATEUR`). `reseaux` is a list of `(chemin . ann)`; the path (`chemin`) says where the network sits in the
  agent, e.g. `(chaine 0 melange 1 rmlp)` (a bare ANN given in `:reseaux` gets `(i)`, its rank). `propagation` holds
  one rule per setting (`*propagation-defaut*`: `noise`, `temperature`, `verbose` go down as is, `superdaemon` only when
  nil, `learn-fact` not at all): nil, t, `:arret`, `(:cible motif :facteur x :valeur f)` or a function. Propagation is
  an `:after` method on `(setf noise)`, `(setf temperature)`, `(setf learn-fact)`, `(setf verbose)`, `(setf superdaemon)`,
  `(setf latence)` (macro `propager-reglage` for more), so a REPL `setf` and an OSC `/neuromuse/control temperature 0.05`
  (`osc-control` goes through the same generic) both propagate; an embedded `agent` propagates in turn. Motifs
  (`chemin-correspond-p`, `reseaux-de`): t, a rank, a symbol contained in the path, a string (OSC; compared by name),
  a path prefix list, `(:et ...)`/`(:ou ...)`/`(:non m)`, a function. `regler-reseaux agent motif slot valeur` sets one
  slot on the matching networks, bypassing the rules (OSC: `/neuromuse/control regler-reseaux "rmlp" "noise" 0.1`).
  `propager-tout` re-pushes the current values. The rule accessor is `regle-propagation`, not `regle` (that name is
  `perceptron`'s `regle` slot). Builds nothing itself: the paths come from whoever builds the agent.
  Names: an agent's name and its networks' names are always symbols of `:neuromuse`, whatever the current package
  (`symbole-neuromuse`: NAME if free, else NAME-2, NAME-3...); without `:name` an agent is `AGENT`. Each embedded
  network is renamed `<agent>=<path>`, path elements joined by `-`, e.g. `SOLISTE=HORLOGE-CHAINE-0-MLP`
  (`nommer-reseaux`, also run by `(setf reseaux)`; recursive through embedded agents). `renommer ann nom` renames
  and unbinds the old name if it designated that instance; renaming an agent renames its networks too.
  Querying over OSC (`osc.lisp`): `osc-control-server` binds `*osc-expediteur*` (sender address and port) around
  each message; `etat target names...` (OSC `/neuromuse/control état noise temperature`) replies to the sender's IP on
  `*osc-port-reponse*` (9013, or a number among the arguments) with `/neuromuse/valeur <name> <setting>
  <values...>`, `/neuromuse/reglages <name> <readers...>` when no name is given (readers of the class, via
  `sb-mop`), `/neuromuse/erreur <name> <setting> <message>`; `etat-reseaux agent motif names...` (OSC
  `état-réseaux`) once per matching network. Encoding (`osc-valeurs`): numbers as is, t -> 1, nil -> 0, number
  trees flattened, other lists one string per element, at most `*osc-max-valeurs*`. OSC names are
  accent- and case-insensitive (`symbole-osc`, `nom-sans-accents`: "état-réseaux" -> `ETAT-RESEAUX`), and OSC
  strings are UTF-8 under SBCL (as Pd sends them). `examples/pd/neuromuseOSC-CTL.pd` is the control panel
  (settings, play controls, `état` queries, replies on 9013).
- State measures (`src/info.lisp`, Dec. 16, 2026; doc/info-etat.md): slots `info` (records, newest first, no initarg
  so `save` skips it), `info-mesures` (NIL = nothing computed; T or a list of names from `*mesures-info*`; an unknown
  name is refused; setting it to NIL empties `info`) and `info-max` (records kept, 1 by default, NIL = unbounded) on
  `ann`. `:around` methods (macro `moment-info`) on `learn`, `backpropagate` (transformer, lenet) -> `:learn`, and
  `run-mlp`, `run-perceptron`, `run-auto-assoc`, `run-hopfield`, `rappeler`, `run-transformer`, `run-lenet`,
  `run-neocognitron`, `find-winner` (som), `run-esn` (since Dec. 17, 2026) -> `:run` push a plist `(:moment :epoque :temps :couches names <mesure>
  (one value per layer) ...)`; a step that calls another step on the same net counts once (`*info-pas-en-cours*`).
  Measures (`definir-mesure-info`): `:h-binaire`, `:h-repartition`, `:activite`, `:saturation`, on layers given by the
  generic `couches-info` as `(nom domaine valeurs)`, domain from the transfer function (`domaine-fonction`: `:unite`,
  `:bipolaire`, `:distribution`, `:reel`). The measures themselves (`domaine-fonction`, `probabilites-couche`,
  `*mesures-info*`, `definir-mesure-info`, `entropie-binaire`) are pure functions in `src/information.lisp`;
  `info.lisp` keeps the per-class layers, the moments and the readers. For this, `mlp`/`rmlp` keep their hidden activations in the new slot
  `couches-cachees` (set by `run-mlp` and `learn`) and the transformer its FFN hidden layer at the last position (same
  slot name, set by `transformer-forward`); neither slot has an initarg. The transformer's and cnn's `save`, which
  wrote every slot, now skip slots without initarg (as the mlp's does). Read-only: learning and play are bit for bit
  identical with or without measures (tested). `agent` has `info-mesures`, propagated (rule `t`); `info-reseaux`,
  `derniere-info`, `serie-info` read records. Not done: mutual information (needs a window of steps), OSC sending.
- `som` (`src/som.lisp`, subclass of `ANN`) — self-organizing (Kohonen) map. `net` is a flat list of
  `neuron` instances; `topology` describes the map's spatial layout for neighborhood computation.
  The `distance` slot names the input-space distance function, called as `(distance x w)` on the
  input and the neuron's (noise-jittered, cf. `temperature`) weights through `neuron-distance` — the one
  place `find-winner` and `learn` measure input/neuron mismatch. Default `'euclidian`, i.e. the usual
  Kohonen d(x, w). Until 2026 `find-winner` compared the input to the neuron's *activation* x*w
  instead; that historical distance is now an ordinary function, `neuromuse-distance` (`maths.lisp`),
  selectable with `(setf (distance som) 'neuromuse-distance)`. It has odd properties (ranking blind to
  input amplitude and sign; ideal neuron w = (1 ... 1) for every input, which `learn`'s pull of w
  toward x contradicts) — keep it for replaying old pieces, not as a default. `(output neuron)` still holds
  the neuron's *activation* input*weight (computed in the same pass by `neuron-distance`, same
  formula and same per-component noise draw as `activation`), whatever the `distance` — it is what
  the GUI and `trace-activation` read, as for mlp/perceptron. The weights themselves, without noise,
  are read with the `weights` generic (`neuromuse-main.lisp`, method on `neuron`). The *grid* distance between a neighbour and the winner, in `learn`, is a separate
  slot, `grid-distance`, which only names the *metric* (`'euclidian` by default, as always before;
  `'chebyshev`, square neighbourhood matching `voisins`'s window; `'manhattan`, diamond), applied to
  grid coordinates — never the `distance` slot, which is about input space: `neuromuse-distance` on
  grid coordinates would depend on the winner's absolute position on the map. The grid's *topology*
  lives in the `topology` slot, as optional properties after size and dimension, e.g.
  `'(144 2 :lattice :hex :boundary :torus)` (kept by `init` and written by `save`): `:lattice`
  `:square`/`:hex` (odd rows half a cell to the right, six neighbours at distance 1), `:boundary`
  `:bounded`/`:torus` (opposite edges joined; even side required for a hex torus). `learn` reads it
  once and passes it as plain values — `:side`, `:lattice`, `:boundary` keywords — to the
  `grid-distance` function and to the `neighbourhood` function (`voisins` wraps the window modulo the
  side when `:boundary :torus`); `maths.lisp` thus never reads ANN slots. The metric functions
  (`euclidian`, `chebyshev`, `manhattan`) accept these keywords and delegate to `grid-metric`
  whenever the topology isn't a bounded square grid: on a torus, the shortest distance to the copies
  of the other point shifted by ±side on each axis; on a hex grid, `euclidian` measures planar
  distance between hex positions and `chebyshev`/`manhattan` count hexagonal steps. Without keywords,
  `euclidian` is the plain distance it always was (an `:around` method on the generic). Neuron
  numbering (`2d`/`d2`) is the same square indexing for every topology; only positions, hence
  distances, change. `voisins`'s bounded window used to keep duplicate coordinates at the
  edges (`remove-duplicates` compared lists with the default `eql`), so edge and corner neurons were
  corrected several times per `learn` step (a corner winner 4 times); fixed with `:test #'equal`
  in October 2026, which also changes `rosom`, the other caller of `voisins`. `save` writes `neighbourhood` when it is a
  named function. Input-space alternative: `'cosine` (1 - cos(x, w), direction only).
  Since Dec. 2026, optional **STDP** on the input synapses (`stdp` slot, `:stdp` initarg; nil by default, `learn`
  then bit-for-bit unchanged): t or a plist over `*stdp-defaut*` (`:a+ 1.0 :a- 1.05 :tau+ :tau- 0.02 :pas-temps
  0.01 :seuil .5 :detection :niveau|:montee|:analogique :mode :ajoute|:remplace :comparer :entree|:trace :reponse
  :evenement|:toujours :bornes (0 1)`; an unknown key is an error). Online two-trace STDP (Song, Miller & Abbott
  2000), one `learn` = one frame: `stdp-avancer` decays the traces and turns the input into presynaptic impulses;
  `stdp-appliquer` depresses w_ki by lf a- y_k s_i (w - wmin) when an input spikes after neuron k responded, and
  potentiates the responding neurons by lf a+ h_k x_i (wmax - w), lf = `learn-fact`, h_k = 1 for the winner and the
  neighbourhood Gaussian (rate 1) for its neighbours; with `:reponse :evenement` the map only responds on frames that
  carry an input impulse. `:comparer :trace` makes `neuron-distance` (so `find-winner` and `learn`, through
  `entree-comparee`) compare the weights with the presynaptic trace instead of the frame: the map sees the order of
  recent events. `stdp-ecouter` = advance the traces + `find-winner`, for recognition without learning;
  `oublier-stdp` resets the traces (between sequences; `init` does it too). `save` writes the `stdp` setting, not the
  traces. `:reponse :potentiel` makes the neurons integrate-and-fire (Masquelier & Thorpe 2007, Diehl & Cook 2015;
  `stdp-integrer`): potential u_k decays by exp(-dt/`:tau-m`) and receives sum_i w_ki s_i, the neuron most above its
  threshold `:seuil-tir` (1 + a_k) fires alone and all potentials reset (winner-take-all); `learn`'s winner is that
  neuron, and a frame without a spike corrects nothing; a_k += `:adaptation` per spike, decays by `:tau-seuil`
  (homeostasis; `seuils-adaptes`, written by `save`); `:somme-poids` renormalizes each neuron's weight sum;
  `stdp-ecouter` then returns the firing neuron or nil (thresholds frozen). INIT's weights are +-0.25: set them
  positive first. Note u = w . (leaky trace of the impulses): the same order information as `:comparer :trace`, read
  by a dot product and a threshold instead of a distance. `:regle` (Dec. 2026): `:multiplicative` (default, soft bounds: dw
  proportional to wmax - w / w - wmin; unimodal weights, no competition between synapses, van Rossum et al. 2000) or
  `:additive` (dw = lf a+- trace, clipped to `:bornes`: competition, bimodal weights, Song et al. 2000). Measured on a
  monophonic motif hidden in noise (one channel per pitch, one integrate-and-fire neuron): multiplicative drives all
  weights to ~0.6, additive keeps a bimodal set but zeroes most of the motif's channels (probably because a pitch that
  both precedes and follows the spike within the motif is depressed at least as much as potentiated); neither makes
  the neuron selective. Measured (tests): rule exact against exp(-dt/tau); two orders of the same 4 events (0 1 2 3 / 3 2 1 0) get
  distinct winners with `:comparer :trace` (0/4 shared over 3 seeds, 4/4 without STDP), and the winner of an event
  weighs the channel before it more than the one after it (0.79 vs 0.10 for every seed; Kohonen on the trace alone: 0.51-0.59 vs 0.16-0.38).
  `error-scaling` sets the neighbourhood Gaussian's width in `learn` (`neighbourhood-width`):
  `:normalized` (default) is `radius` × min(1, error / `max-error`), `max-error` being the largest
  winner error seen since `init` (PLSOM-like; at full error it is exactly the classic
  `exp(-d²/(2·radius)²)` commented above `gaussian-hat`); `:raw` is the historical width = the
  neuron's raw error, in input units rather than grid cells. `'neuromuse-distance` + `:raw` reproduces
  the pre-2026 `learn` except at the map's edges, where the old duplicate corrections are gone
  (before that fix it matched bit for bit: identical weights after 15 epochs on a 12x12 map, same
  seed). A zero error no longer makes `learn` fail (`neighbourhood-correction`). Maps written by
  `save` before this change carry `(distance it) 'euclidian` but meant the activation distance: reload
  them with `(setf (distance it) 'neuromuse-distance (error-scaling it) :raw)` to keep their behaviour.
- `rosom` (`src/rosom.lisp`, subclass of `som`) — "recurrent oscillatory SOM": pairs a content SOM with
  a context SOM (`net` is `(content-neurons context-neurons)`) plus phase/frequency-like state
  (`input-context`) so winners synchronize over time. Its training step is a `learn` method, like
  `som`'s — this used to be a separate plain function, `rosom-learn`, taking `radius`, the learning
  rate, `entrainement-rate`, `noise-som` and `noise-rosom` (then named `temp-som`, `temp-rosom`) as explicit arguments on every call (`input`
  too, never read from `(input rosom)`), because none of those last three had a slot to read from
  above `rosom`. Renamed into `learn` by adding `entrainement-rate`/`noise-som`/`noise-rosom`/
  `content-on`/`context-on` slots to the `rosom` class (defaults `0.0`/`0.0`/`0.0`/`1`/`1`, same
  "off until you set it" convention as `learn-fact`/`temperature`) and wrapping the function's unchanged
  body in a `let` that reads all of it — `radius`/`learn-fact`/`verbose` included — off `self` instead:
  set them once with `setf`, then call `(learn a-rosom)` repeatedly, exactly like `som`. (Before this,
  `(learn a-rosom)` fell through to `som`'s own method and failed deep inside `find-winner` with a
  confusing "no applicable method for `ID`" error, since `(net rosom)` isn't a flat neuron list — same
  problem `rosom`'s `gui-snapshot`/`activation-state`/`save` methods guard against explicitly, below.)
  Dec. 12, 2026: the winner is chosen by one function, `rosom-gagnant`, for both `learn` and `find-winner` (which
  used to compare the input to the activation x*w, without the context, and could name another cell). Response
  max(0, 1 - d_content)^content-on x max(0, 1 - d_context)^context-on x (1 - 1/A): the two similarities are clipped
  at 0 (two distances > 1 used to give a positive product, so a cell far from the input on both maps could win);
  when no response is positive (always at the first step, A = 1 everywhere), the cell nearest the input, random only
  among exact ties (it used to be a random cell). Bit for bit as before whenever the old code had a positive response
  (checked over 300 steps with noise: winners, both maps' weights, context). `learn` stores the index in `winner` and
  prints its summary line only when `verbose`; `find-winner` returns `(k response)`, stores k in `winner` too (read the
  slot rather than calling `find-winner` again: each call recomputes every distance and redraws the noise) and does not
  advance the context, so after `learn` read `(winner r)` (`examples/rosom-sine-demo.lisp` does).
  Slot `model` (Dec. 2026): `:cirm-2004` (default, the code above, unchanged bit for bit), `:kaipainen-2003`
  (Kaipainen & Ilmonen, Neurocomputing 55, 2003, of which the 2004 code is a transcription, eqs. in the comment above
  `vecteur-unite`; rewritten Dec. 12, 2026 once the paper was read, the same day it was first added from Hynna &
  Kaipainen's description only): context = phase A/Z reset to 0 above 1 (`conteur-2003`; 2004 clamps at 1), period
  detection Z_winner = A_winner (eq. 6, missing in 2004), entrainment of eq. 8 only (2004 also adds
  `entrainement-rate` to every Z each step, so all periods end equal: 241 after 2400 steps at 0.1), and slot
  `transfert`: `:rms` (default, |v - w|/sqrt(dim), in [0, 1] since the paper bounds P, V, S to ]0, 1[) or `:hynna`
  (TF1 of Hynna & Kaipainen, "Activation-Based Recursive Self-Organizing Maps": unit vectors, 1 - |v' - w'|/2, weights
  learnt toward the normalized input/context, `vecteur-unite`; useless on a one-channel input). Measured (paper 3.2):
  100 cells, a sine of period 60 to 160 steps, 2400 steps: median period within 2 %, 52-94 % of the cells within
  10 %; period 40 gives 80) or `:kaipainen-1997`, the
  ROSOM of Kaipainen, Papadopoulos & Karhu, MAICS-97 pp. 35-40 (equations numbered as in the paper, in the comment
  above `etat-rosom-1997`): one map over (x', gamma S') — its input weights in the content neurons, its context
  weights in the context neurons, so `net` keeps its shape —, normalized Manhattan distance, winner = max R S^epsilon
  (`drive`), oscillating state S(A) (`etat-rosom-1997`, `amplitude-etat`, `decroissance-etat`), winner's age back to
  tau A_K (`tau-age`, `age-optimal`), the others age by one global `cadence` T (1/T = cycle length in steps, initially
  1/`duree-cycle`), T adapted by eta (1 - e) T (A_winner - A_K) R (`vitesse-cadence`, clipped to ]0, 1]), smoothed
  error e (`inertie-erreur`), weights pulled with beta = `learn-fact` x e and sigma = `radius` x e, noise
  `temperature`. Not in the paper, chosen here: `normalisation` of x and S (`:somme` default, `:max`, nil), eta 0.1,
  initial ages A_K, e(0) = 1, eq. 10's printed sign (W - U) read as a typo. State slots `ages`, `etats`, `erreur-lissee`,
  reset by `init` (`reinitialiser-rosom-1997`). Tested on the equations (eqs. 4, 7, 8 checked on the paper's page
  images). Without noise the cadence freezes: R varies by a few percent, S by ~30 % around its peak, so the winner
  is the cell at age 1, and once the cycle is a whole number of steps every winner has exactly A_K and dT = 0. With
  the eq. 9 noise (`temperature` 0.01; default 0, the paper gives no value) the fig. 4 setup (36 cells, 23-point
  ABACABAD, initial cycles 10 to 50) ends at cycles 22-29, mostly 24-26 (paper: 23, sometimes 12); start 10 never
  moves. The winners' period is the cycle + 1 (eqs. 3, 5, 6). See doc/rosom-et-rsom.md section 5.

- `rsom` (`src/rsom.lisp`, subclass of `som`, Dec. 2026) — recurrent SOM (Varsta, Millan & Heikkonen, ICANN'97;
  Koskela, Varsta, Heikkonen & Kaski, "Temporal Sequence Processing using Recurrent SOM"): each cell integrates
  its difference to the input, y_i <- (1 - a) y_i + a (x - w_i) (`fuite` a, default 0.8; slots `ecarts-integres`,
  `ecarts-avant`), winner = argmin |y_i|, and its neighbours move toward their own y_i (eq. 2 with y). Everything
  else is `som`'s: `init`, topology, `voisins`, `grid-distance`, `neighbourhood-width`/`error-scaling`, the GUI
  (it writes `(distance neuron)` = |y| and `(output neuron)` = x*w), `activation-state`, `etat-symbolique`, `edges`,
  `save` (which now writes the instance's class and, for an rsom, `fuite`; not the y's), the UDP/OSC servers. Not
  used: `distance` (|y| is Euclidean, as in the paper), `noise`, `stdp`. One time step = one new input: `(setf
  input)` marks it, and the first `find-winner` after it (which `learn` calls) advances the y's; further calls on the
  same input recompute that step without advancing again (like rmlp's `meme-pas`). `oublier-ecarts` resets the
  memory between sequences; recognition = `learn` with `learn-fact` 0, or `find-winner`, which also stores the rank
  in `winner`. Tested: leak 1 gives `som`'s weights bit for bit; on the paper's synthetic task (5 noisy symbols, 25
  cells, all 25 ordered pairs), 4000 steps with the radius shrinking 2 -> 0.3: leak 1 sees 5 pairs, leak 0.8 sees 20
  (23 with 50000 steps and radius 3 -> 0.1; the paper reaches 25).
  Found on the way (fixed): `som`'s `topology` initform was the literal `'(euclidian 2)`, shared by every instance,
  and rosom's `init` `setf`s its car and cadr in place, so after one rosom of 9 cells every new som had a grid of
  dimension 9; the initform is now `(list 'euclidian 2)` and rosom's `init` copies the list first.
- `src/fidelite.lisp`, optional system `neuromuse/fidelite` (depends on `:refrains`, Fred's GPL-3.0
  morphology library, `~/projets/refrains`; kept out of the core like `neuromuse/gui`): fidelity of a played
  song to a true one. Bands -> levels 0..5 (`niveaux`), one alphabet per species by `refrains:class-num` on
  the true songs' non-silent frames (`alphabet-chants`, deterministic initial centres), every frame (true or
  played) gets its nearest centre (`transcrire`); measures (`*mesures*`) normalized by their value for
  silence. Retained by Fred from the battery `examples/fidelite-batterie.lisp` (Nov. 2026):
  `*poids-fidelite*` = 2·frame euclidean + 1·edit distance of transcriptions + 2·|ΔShannon entropy|, 24
  classes (5 inversions / 1092 pairs). No DTW, no note-boundary Hamming (Fred's decisions).
  Two representations (`*representations*`, `representation-chants`, `avec-representation`): `:bandes` and
  `:hauteur-niveau`, a pitch + level transcription (`*chants-hn*`, data kept outside this repository; frames `(h n)` aligned frame
  for frame with the band file: n = level of the spectral peak 1.6–8.8 kHz on the same 0..1 dB scale, h =
  log2(f/1600)/log2(8800/1600), zero-padded FFT + parabolic interpolation + 3-frame median inside notes, `(0 0)` when
  unvoiced). Its levels (`niveaux-hauteur-niveau`): 12 pitch levels (`*hauteur-classes*`) x the 0..5 level; the
  retained weights give 7 inversions / 1092 on it. `niveaux` calls `*niveaux-trame*`, which `mesure-fidelite`
  captures in its closure (SBCL threads don't inherit dynamic bindings). `evoluer` and `batterie` take
  `:representation`.

The `neuromuse` system must load on its own: no file in `src/` may depend on code that lives outside this
repository.

Instances are not just returned values — `initialize-instance :after` methods intern a fresh symbol
for each instance via `make-new-symbol` and bind the instance as that symbol's value (e.g. creating an
`ann` binds a global like `ANN-3` to the instance). Code elsewhere treats network names as symbols and
uses `eval`/`symbol-value` to dereference them; keep this in mind when reading or writing methods that
take a "network" argument, since it may be a symbol, a `neuron`/`ANN` instance, or a list depending on
the generic function (see the `net`/`id` generic methods in `src/neuromuse-main.lisp` for the
symbol/list dispatch pattern used throughout). This naming is `ANN`'s own `:after` method's job; `som`
and `rosom` each only add their own `:after` for what `ANN`'s doesn't already do (triggering `init` for
`som`; nothing extra for `rosom`, beyond a fallback name for anonymous construction — see below). They
used to *also* redo the naming unconditionally, which is actively wrong, not just redundant: CLOS runs
every applicable `:after` method, least-specific first, so `ANN`'s ran first and correctly bound e.g.
`PINSON-SOM`, then `som`'s ran again and, seeing that name already taken, gensymed `PINSON-SOM-129`
instead and overwrote `(name self)` with it — the original global stayed correctly bound (so ordinary
`(learn-fact pinson-som)`-style code never noticed), but `(name pinson-som)` itself, and anything reading
it (the GUI status line, `save` — see "Reading and writing a network to a file" below), was wrong for
*every* `som`/`rosom` ever given an explicit `:name`. Fixed by only redoing the naming when no `:name`
was given (anonymous construction still needs it, or an anonymous `som`/`rosom` would end up called
`ANN-n`/`SOM-n` instead of `SOM-n`/`ROSOM-n`).

Networks are constructed via macros, not `make-instance` directly: `make-perceptron`, `make-MLP`,
`make-rMLP`. Since Dec. 12, 2026, `make-MLP`/`make-rMLP` take, after the hidden sizes, `:hidden-fun`/`:out-fun`
(written `relu`, `'relu` or `#'relu`), `:slope` and `:biais` (values, evaluated; `initargs-fonctions`; the sizes end at the first keyword, `separer-tailles-options`; an unknown key
is an error at macroexpansion), e.g. `(make-mlp net 3 1 8 8 :hidden-fun relu)`. Each expands to code that builds the instance at load/run time (a `defvar`/`setf` wrapping
a `make-instance` form) and guards against clobbering an existing network bound to the same name (via
`ann-p` + `warning-msg`). These macros used to splice a *live instance*, built at macroexpansion time,
directly into their expansion — which only worked when the call was interpreted at the REPL, not when
compiled (SBCL has no `make-load-form` for these classes, so `compile-file` errored with "don't know how
to dump ..."). This broke as soon as anything (the ASDF-compiled test suite) actually called them from a
file. Fixed by having the macros return *code* that constructs the instance, not the instance itself. If
you add a similar constructor macro, follow the same pattern: return a form, don't embed a runtime
object literal in the expansion. `copy-MLP`/`duplicate` (also in `mlp.lisp`) are commented out — they
called an undefined `copy-net` and referenced a nonexistent `:parent` initarg; shelved rather than
half-fixed, since net-copying was never actually designed.

`structure-slot-names` (`src/read-write.lisp`) — used by `mlp`'s and `neuron`'s `save` methods to
list a class's slots — is implemented via `sb-mop:class-slots`/`sb-mop:slot-definition-name` (SBCL-only;
the upstream version was commented out and had `+sbcl` instead of `#+sbcl`, so it never actually ran).
`save`'s output isn't a perfect round-trip yet: `mlp`'s `save` method only wraps list-valued slots in a
quote when printing, so a non-list slot holding a symbol (e.g. `:name`) prints unquoted and would be read
back as a variable reference, not a literal — a pre-existing quirk, not something this pass redesigned.

The `:neuromuse` package exports nothing from its own `defpackage` form (`src/neuromuse.lisp`). Instead,
`src/udp.lisp` (last file in the `.asd` load order) ends with a `do-symbols` sweep that exports every
symbol interned in `:neuromuse` so far — restoring the same unqualified,
load-and-use-everything-at-the-REPL visibility the code had before the 2021 package split (when
everything lived directly in `:cl-user`). This is why a separate consumer package like
`neuromuse-test` (which `:use`s `:neuromuse`) can see `logistic`, `make-mlp`, `in-size`, etc. unqualified.
If you add a new top-level `src/` file to the `.asd` `:components` list, put it *before* `udp.lisp`, or
the export sweep won't see its symbols. (`src/gui.lisp` isn't in that system at all, so the sweep never
reaches it; it exports its own entry points from its `defpackage`.)

### Math / utility layer

`src/maths.lisp` and `src/misc.lisp` (split from a single `maths&misc.lisp`) have no dependencies on
`mlp`/`som`/`rosom`/`udp` and provide everything the network code is built on.

`src/maths.lisp` — the numerical/matrix core:
- Activation/transfer functions as generics dispatching on `number`/`list`/`vector`: `binary`, `sign`,
  `logistic`, `sigmoide`, `linear`, `relu` (Dec. 2026, with its derivative in `transfer-signal-error`; also the
  neocognitron's phi), `softplus` (Dec. 12, 2026: log(1 + exp(slope x - thresh)), the smooth relu, same arguments;
  `softplus-stable`; derivative slope sigma(slope s - thresh) from the sums), `boltzmann` (all take `:thresh :noise
  :learn :slope`). The slope divides in `logistic` but multiplies in `relu`/`softplus`/`linear`; an mlp/rmlp has
  `slope` (hidden layers) and, since Dec. 12, 2026, `out-slope` (output; nil = `slope`, bit for bit as before,
  `pente-sortie`), used by `learn` and `run-mlp`. Same day, slot `biais` of mlp/rmlp: nil (default, no hidden
  biases, bit for bit as since 1999), t (one bias per hidden cell, created at zero by `biais-mlp` on first use), or
  a list per hidden layer; added to the weighted sum before `hidden-fun`, learnt like the weight of a constant input
  (`corriger-biais`, through `accumulate-weights`, so `radius` too), kept apart from `net` (matrix shapes, saved
  files, GUI, `edges` and the GP bank unchanged); `clear` resets them to zero; not agitated by `temperature`; the output
  layer still has no bias. Gradient checked against finite differences (mlp, rmlp). With a single slope, relu hidden layers and a logistic output, the
  two effects cancelled exactly for one hidden layer. `random-listarray` (uniform
  ±1/sqrt(cols) init of a list-of-lists matrix) moved here from `transformer.lisp`, shared with `cnn.lisp`.
  Dec. 2026, numerical robustness: everything computes in single precision (`(float x)`, literals, `(random 1.0)`),
  where SBCL signals FLOATING-POINT-OVERFLOW once `exp` exceeds 88.7; `logistic`, `sigmoide` and `boltzmann-distr` go
  through `logistique-stable` (old formula, bit for bit, for z >= -80; exp(z)/(1 + exp(z)) below), and
  `boltzmann-distr` at temperature 0 is the step 1 / 1/2 / 0 (it overflowed below the threshold). `cosine` is computed
  as |a/|a| - b/|b||^2 / 2 (1 - ab/sqrt(aa bb) cancelled to 0 under an angle of 3e-4 rad), and
  `taux-information-predictive` as a sum of non-negative divergence terms in double precision (H(P^2) - H(P)
  cancelled). Derivatives (`transfer-signal-error`, `:sommes :thresh :slope`): the logistic one is computed from the
  weighted sums kept by the forward pass (`derivee-logistique`, e/(1+e)^2 with e = exp(-|z|); o(1 - o) was 0 once o
  rounded to 1.0, x >= 17), and all three now include the slope (logistic /slope, linear and relu x slope; it was
  ignored), so `slope` can be varied by hand (OSC `/neuromuse/control slope 2.0`) or by a GP. `learn` of mlp/rmlp,
  `lenet` and the transformer pass their sums; checked against finite differences (tests). Same change: `run-mlp`'s
  hidden layers now use `slope` too (only the output layer did), and mlp `learn` read the wrong layer from the third
  hidden layer on (`(nth (1- down) ...)` on a newest-first list). Not changed: absorption of weight updates below
  half an ulp.
- Matrix/vector algebra on plain lists (not CL arrays), e.g. `multiply-matrix-and-vector`,
  `multiply-two-matrices`, `add-2-matrices`, `transpose`, `hadamar-product`, `substract-2-vectors`.
- Distance/error: `euclidian`, `euclidian-fast`, `neuromuse-distance` (historical SOM distance d(x, x*w), see `som`
  above), `cosine` (input space), `grid-metric` with `chebyshev`/`manhattan` and
  `euclidian`'s topology keywords (for a SOM's `grid-distance`; formulas in their docstrings), `hex-position`/
  `hex-steps`, `check-error` (returns a single summed error value, not
  a list), `compare-vectors`.
- Temperature and noise (Dec. 19, 2026; doc/temperature.md): `temperature` acts on the connections, `noise` on the cell
  outputs. They replace `net-temp` and `temp`, removed without alias after v2026.12.2, the last backward-compatible
  release; `tools/convertir-temp.lisp` (not in the `.asd`) writes a converted copy of a network saved before. Both are
  generics with an optional amplitude: `(temperature r)`/`(noise r)` read the slot (readers are hand-written methods,
  not `:accessor`s, hence the special case in `noms-reglages`, osc.lisp), SETF sets it; `(temperature r p)` returns an
  agitated copy of `(net r)` (arrays: only non-zero weights, so no connection is created), `(noise x p)` an agitated
  number/list/array; `(noise ann p)` and `(temperature agent p)` are errors. P zero or NIL: the data itself, no draw.
  In play the draws are on a copy; in `learn` of `mlp`, `rmlp`, `transformer`, `lenet` (and rosom `:kaipainen-1997`) they
  stay in the learnt weights, on purpose; not in the other classes. `noise` has one law per family (replacement by a random value
  with probability p for bounded outputs, `remplacer-au-hasard`; Boltzmann temperature for `hopfield-boltzmann`;
  additive Gaussian for the `esn`'s linear readout). `hopfield-continu` draws the connections once per relaxation;
  `hopfield-moderne` agitates its stored patterns; `som` and `rsom` read `temperature` only (+-p,
  `tirage-synapse-som`); rosom: `temperature` on `activation` (and on the weights for 1997), `noise-som`/`noise-rosom`
  on the two maps' distances (+-p/2).
  `src/bruit.lisp` (Dec. 17, 2026, loaded right after `agent`): generic `noise-settings` = the noise settings a network
  reads, as keywords naming SETF-able accessors (`:temperature :noise` by default; perceptron drops `:noise` with a
  `binary` out-fun; rmlp adds `:bruit-forcage`; som and rsom `:temperature` only; rosom `:temperature :noise-som :noise-rosom`, or
  `:temperature` for `:kaipainen-1997`; an agent: its own two plus its networks'). `noiser cible &rest
  (cle valeur ...)` sets the ones the target reads and warns about the others (second value: the ignored keys); keys
  may be OSC strings (`/neuromuse/control noiser temperature 0.05 noise-som 0.1`). On an agent, `temperature`/`noise`
  are set on the agent (its propagation rules apply), the other keys go to each network that reads them. A class
  with another noise setting adds a `noise-settings` method. A value may be a function of the current value (applied once).
  Noise programme: slot `noiser-fct` on `ann` (and `agent`), no initarg (not saved), a plist `(key function ...)`;
  at the start of each step (the `moment-info` :around methods of `info.lisp`, now also active when only
  `noiser-fct` is set, once per outer step), `appliquer-noiser-fct` sets each key to `(function net)` (nil = leave it).
  Setting it keeps only the keys the network reads (warning), errors on a non-function; a function that signals an
  error is dropped from the programme with a warning, the step goes on. On an agent, each network gets the entries it
  reads (no propagation rules).
- `noise` (replaces the old `noiser` of the 2001-2003 code in `legacy/`, which did what `noise` does; the name
  `noiser` now belongs to the noise-settings generic above) — random perturbation of a number/list/vector/array (arrays: a copy,
  float element type kept); weight jitter goes through `temperature` (above).
- Gotcha: `ANN`'s `learn-fact` slot defaults to `0.0`, and `make-MLP`/`make-rMLP` don't override it — a
  freshly-constructed net won't learn anything from `learn` until you `(setf (learn-fact net)
  ...)` yourself (see `examples/mlp-test.lisp` or the `tests/neuromuse.lisp` MLP subtest).
- SOM topology/neighborhood helpers: `2d`/`d2`, `3d`/`d3` (index <-> spatial coordinate conversion),
  `voisins` (neighborhood lookup), `gaussian-hat` (Mexican-hat-style learning rate falloff).
- Information dynamics (Abdallah & Plumbley 2009, Dec. 2026; doc/dynamique-information.md; moved on Dec. 16, 2026
  from `maths.lisp` to `src/information.lisp`, loaded right after it, pure as well): `normaliser-comptes`,
  `entropie` (nats), `probabilites-transition` (on `transition-matrix` counts), `distribution-stationnaire`,
  `taux-entropie`, `taux-information-predictive` (PIR = H(P^2) - H(P), via `multiply-two-matrices`, both terms
  weighted by P's stationary distribution, computed on the lazy chain (P+I)/2 so it converges for periodic P),
  `poids-etats`/`completer-lignes-non-observees` (`information-sequence`: H weighted by observed transition
  frequencies = empirical conditional entropy; PIR stationary-weighted, >= 0, unobserved rows = symbol frequencies;
  same values as refrains' `markov-information`/`entropy :mode :pir`/`information-dynamics`, in nats), `coder-sequence`
  (any elements -> 0..N-1, via `inventaire-h`), `information-sequence`, the incremental struct `observer`
  (`make-observer`, `ecouter` -> surprise, uncertainty, predictive information, with `alpha` smoothing and `oubli`
  forgetting), `dynamique-information`, `surprise-prediction`. Pure: the per-class side is in `read-write.lisp`,
  `etat-symbolique` (som: winner read from neuron distances; default: argmax of `output`; perceptron: its output
  pattern; memoire-associative: recalled pattern; hopfield-moderne: index of the most attended pattern; rosom:
  error), next to `activation-state`. The generic `symboliser` (`information.lisp`, with `indice-max`, moved there
  from `read-write.lisp`) turns an event into a symbol: number rounded, one-element sequence its element's symbol,
  longer number sequence its argmax, an `ann` its `etat-symbolique` (method in `read-write.lisp`), an observateur its
  last symbol, anything else itself (it replaced `symbole-par-defaut`, Dec. 16, 2026). The listener is the class
  `observateur` (`src/observateur.lisp`): since Dec. 16, 2026 a subclass of `agent`, mode `:observateur` (it was a
  subclass of `ann`; it has no weights, it counts transitions), loaded after `agent`, with its own `epoch`; it wraps an
  `observer`; `learn` listens to one event -- `source` if not nil (a reference only: not in `reseaux`, nothing is
  propagated to it), else `(input self)`, turned into a symbol by `fonction-symbole` (nil by default = `symboliser`;
  was the `symboliser` slot) -- and puts (surprise uncertainty predictive-info) in `output` and `history`; `clear`;
  `(setf alpha)`/`(setf oubli)` also update the model (so OSC control works); `make-observateur`. A network can carry
  observers: slot `observateurs` on `ann` (no initarg, not saved), `ajouter-observateur ann &rest initargs` (source the
  network, named `NET/OBS`, `NET/OBS-2`..., renamed with the network by `renommer`/`nommer-observateurs`),
  `retirer-observateur`. They listen after each step that `info` records (`moment-info` in `info.lisp`, also active
  when `info-mesures` is nil but observers exist; observer slot `moments`: t or a list of `:run`/`:learn`); an error
  while listening is kept in `(erreur observateur)` and does not break the step; when `info-mesures` is set, records
  get `:observateurs` (names), `:surprise`, `:incertitude`, `:info-predictive` (one value per observer, nil if it did
  not listen); `serie-info` reads them by observer rank or name. Bit for bit identical with or without observers
  (tested). UDP/OSC input and output servers in udp.lisp/osc.lisp (one
  event per message; measures sent at `/neuromuse/information`), tested end to end on localhost. Beware: `alpha` is
  added to each of the `taille` cells of a prediction (mass alpha x taille for the unexpected).
- `inventaire` / `inventaire-h` — generic tally: distinct elements of a list and their occurrence counts,
  in first-seen order (`inventaire-h` is the same thing via a hash table, O(n) instead of `inventaire`'s
  O(n^2) `assoc` scan on large lists). Not neural-net-specific; moved here from `examples/pinson_som.lisp`,
  where they were first written to summarize which grid cell a SOM's winner lands on across many inputs.
  Neither is called from any `learn`/`train-*` method yet — they're post-hoc analysis tools invoked from
  the REPL/examples; wire one in directly if a training method ever needs this kind of counting internally.
- `transition-matrix` (sequence, size) and `cos-similarity` (two same-size 2D arrays, treated as
  flattened vectors) — same story as `inventaire`: moved here from `examples/pinson_som.lisp`
  (`cos-similarity` as `compare-transitions`), where they built and compared a SOM's per-song
  transition matrices (`compare-pinson-chants-transitions`, still there, now just calling both) —
  nothing about either computation is SOM- or neural-net-specific. Moving `transition-matrix` dropped
  its `size` argument's pinson-specific default (`*pinson-som-size*`); callers now pass it explicitly.

`src/misc.lisp` — generic Lisp utilities and UDP wire-format conversion, loaded *before* `maths.lisp`
since `maths.lisp`'s matrix functions (`add-2-matrices`, `hadamar-product`) default-call `make-listarray`
from here:
- `make-listarray`, `ldlp`/`ldvp`, `round1`, `test-t`, `get-time`.
- String/wire-format conversion for the UDP layer: `st2v`, `st2list`, `vector2string`/`v2st`,
  `list2string`, `buf2string`, `split`.

### Reading and writing a network to a file (read-write.lisp)

`src/read-write.lisp` holds the library's file I/O for a network: `save` (serializing a `neuron`/`mlp`
instance to a reloadable Lisp form, together with its one helper `structure-slot-names` — moved here
from `neuromuse-main.lisp`/`mlp.lisp`, where its methods used to be split across the two files for no
reason tied to what they do) and `trace-activation` (below), added together with this file as a single
place for "write a network's state to disk" rather than splitting that concern by which file a class
happens to be defined in.

`save` for a `som` can't just dump every slot via `structure-slot-names` the way `mlp`'s does: `net` is a
list of `neuron` instances, not numbers, and `neighbourhood` a function (`#'voisins` by default) —
neither reads back with `~S`. Instead it writes one `(let ((it (make-instance 'som ...))) ...)` form:
`make-instance` (re-triggering `init`, so freshly and correctly wired `neuron`s) for the topology, then
`setf`s for the actually-useful config (`topology`, `radius`, `learn-fact`, `temperature`,
`distance`, `epoch`) and each neuron's `net` (its learned weights — the only part of a neuron's own state
that matters for reuse; `age`/`output`/`distance` are left at their defaults). Everything operates on the
`it` binding rather than on a form referencing `(name self)` by symbol a second time, deliberately: if
that name is already taken when the file is reloaded, `initialize-instance` picks a different one (see
above), and separate top-level forms built around the original name would silently miss the instance
actually created. `rosom` gets a guard method that errors clearly instead of misreading its
`(content-neurons context-neurons)` net the same way `som`'s does, matching `gui-snapshot`'s and
`activation-state`'s `rosom` methods.

`trace-activation` lets any training/running loop log a network's activation over time without
changing the loop itself: `(trace-activation ann &optional path)` appends one Lisp form (one call, one
line) to `path` — a pure read of `ann`'s current state, like `gui-snapshot` in `src/gui.lisp` — and
returns `ann` (same "returns only itself" convention as `learn` itself, across every architecture that
has one, so it drops straight into a chain, e.g. `(trace-activation (learn som))`).
`read-activation-trace path` reads the whole sequence back as a list, oldest first. What actually gets
written is `activation-state ann`, one generic with one method per class rather than a type-dispatch
inside `trace-activation` itself:
- The default method, on `ann` itself, is just `(output ann)` — works unchanged for `mlp`, `rmlp`, and
  `perceptron` (all three write their current output to that same ANN-level slot), so none of them needs
  its own method.
- `som` gets its own method: `(mapcar #'output (net ann))`, one list per grid cell (`output` here is
  each *neuron's* own slot, set by `activation`/`find-winner` as a per-input-dimension list — not the
  SOM's own `output` slot, which `init` sets once to zeroes and nothing afterwards ever updates). Like
  the SOM viewer in `src/gui.lisp`, this reads values already computed as a side effect of `find-winner`
  (or a bare `activation` call) rather than recomputing anything itself — call one of those first in the
  loop, or the trace just repeats stale state.
- `rosom` inherits `som`, but `(net rosom)` is `(content-neurons context-neurons)`, not a flat neuron
  list, so it has its own method that signals a clear error instead of silently misreading that
  structure — same pattern as `gui-snapshot`'s `rosom` method in `src/gui.lisp`.

### Real-time control (UDP)

`src/udp.lisp` implements the network's real-time I/O, gated by `#+sbcl`/`#+mcl` reader conditionals
(`send-udp`/`receive-udp` under SBCL use `sb-bsd-sockets`). A network can run as a set of independent
threaded daemons driven by its `superdaemon` flag, dispatched via generic functions specialized on the
`ann` subclass (`som` vs `mlp`) rather than the older per-class `som-input-server`-style functions:
- `input-server` — receives data over UDP into `(input ann)`; for a `som` this also computes the winner
  (`(setf (winner ann) (find-winner ann))`, mirroring the `#+mcl` variant a few lines below it — the
  `#+sbcl` version used to call undefined `winner-neuron`/`(setf winner-neuron)` accessors instead, a
  drift bug fixed by bringing it back in line with the working MCL code path) and activation; for an
  `mlp` it triggers `run-mlp`.
- `control-server` — receives `(slot value)` pairs over UDP and `eval`s a `setf` on that slot of the
  network (i.e. remote parameter control, e.g. adjusting `learn-fact` or `noise` live).
- `output-server` — periodically pushes `(output ann)` out over UDP, paced by `(latence ann)`.

The `som` input servers (UDP `input-server`, its `#+mcl` twin, OSC `osc-input-server`) store the winner's *rank* in
`winner` (`rang-gagnant`, `som.lisp`: k from `find-winner`'s `(neuron distance)` for a som or `(k response)` for a
rosom), then call `(activation ann :n (winner ann))` (Dec. 12, 2026). They used to store the pair and read the rank
back with `(car (id (winner ann)))`, which failed on a rosom (`id` has no method on an integer) and left a list in a
slot declared `:type integer`; `winner` now always holds a rank, as `init` and rosom's `learn`/`find-winner` set it.
Tested end to end on localhost (som and rosom, OSC and UDP).

`transformer` has `input-server`/`control-server`/`output-server` (udp.lisp) and `osc-input-server`/
`osc-output-server` (osc.lisp; control goes through the generic `osc-control-server` on `ann`), added Dec. 2026: each
packet or OSC message is one frame, given to `push-input` (sliding window of `window` frames, then
`run-transformer`), and `(output ann)` -- the prediction of the next frame -- is sent back; its UDP `control-server`
sets the slot through `(fdefinition (list 'setf sym))` on the method's own argument, with the name looked up in
`:neuromuse`, unlike the `som`/`mlp` ones (see below). Tested end to end on localhost.

The `som`/`mlp` `control-server` methods write `(setf (,cmd ann) ,val)`, which under `eval` refers to a
*global* `ann`, not the method's argument — a pre-existing bug, left as is.

This is the mechanism referenced in the README for driving Max/PureData or other real-time environments
externally over the network. Threads are started with `mk-process` (`src/neuromuse-main.lisp`), which
wraps `sb-thread:make-thread` under SBCL or MCL's process API under `#+mcl`.

### Visualisation (Ltk)

`src/gui.lisp` is an optional Tk window that watches a live `mlp`/`rmlp`, drawing the synaptic weights
either of two ways — a heatmap (one grid per layer transition, one row per neuron, red = positive /
blue = negative, normalised by the net's largest |weight|) or a layered graph (a circle per neuron,
input layer at the top and output at the bottom, each weight the link from its source neuron down to
the one it feeds, coloured the same red/blue as the heatmap; the input-layer circles are filled grey
in proportion to the value presented and the output-layer ones to the predicted value, white = 0 and
black = 1, hidden circles stay white) — plus the curve of `history-error` and
two status lines (topology + settings; epoch, current error, `input`/`output`/`goal`). A button in the
window toggles between the two views live; `(neuromuse-gui:gui xor :view :graph)` opens straight into
the graph one. It is deliberately *read-only* —
nothing in a training loop has to change for the window to follow it, since `examples/mlp-test.lisp`
already pushes onto `(history-error mlp)`, which is what the curve plots (that list is pushed
newest-first, so the GUI reverses it).

It is its own ASDF system, `neuromuse/gui` (bottom of `neuromuse.asd`), so `:ltk` stays out of the
`neuromuse` system's `:depends-on` and the library keeps loading on a headless machine. Named
`neuromuse/gui` and not `neuromuse-gui` so that ASDF resolves it to `neuromuse.asd` even in a fresh
image — the `neuromuse-test` naming only resolves once something else has caused `neuromuse.asd` to be
read, which is why `asdf:test-system :neuromuse` works but a cold `(asdf:load-system :neuromuse-test)`
would not:

```lisp
(ql:quickload :ltk)                  ; once; needs Tk itself (Debian: apt install tk)
(asdf:load-system "neuromuse/gui")
(neuromuse-gui:gui xor)              ; non-blocking: opens in its own thread via mk-process
(neuromuse-gui:demo)                 ; same window on fake weights, to check Tk/Ltk alone
```

Design points worth preserving if you extend it:
- One generic, `gui-snapshot`, is the only tie between the window and a network class: it returns a
  `snapshot` struct (weights, error series, the two status lines, error threshold) for `mlp`/`rmlp`, or a
  separate `som-snapshot` struct (grid side, per-neuron activity, winner index, winner's output, the two
  status lines — see below) for `som`. Add one more method rather than spreading accessor calls through
  the drawing code. `(net mlp)` is already exactly the structure both the heatmap and the graph view
  want, so the `mlp` method is essentially `(copy-list (net source))` — the `copy-list` freezes the
  list's spine, because `learn` replaces the layer matrices in place while the window is reading
  them.
- The heatmap and the graph view are two independent renderers of that same `weights` structure — see
  `layer-sizes` for how the graph derives each layer's neuron count from the matrices alone (no mlp
  slots involved), so it works unchanged on `demo`'s fake weights too. `viewer-view` (`:heatmap` or
  `:graph`) plus a `(view . topology)` cache key in `viewer-built` decide whether `refresh` has to
  rebuild the canvas items or can just recolour the ones already there.
- What `(output mlp)` holds, since the graph view reads it instead of recomputing a forward pass:
  `learn` (and `run-mlp`) write it with the *current* `(input mlp)`, so it is always the
  prediction for the state on screen. But after `learn` it is the prediction made *before*
  that step's weight update, computed with `(threshold mlp)` subtracted from every neuron's input
  (`logistic`'s `:thresh` — `run-mlp` passes 0, so the two disagree whenever `threshold` is non-zero,
  e.g. .51135 vs .53775 measured for threshold .1) and on weights jittered by `temperature`. Hidden
  activations are not kept anywhere (local variable in `learn`), hence not drawn. For an
  `rmlp` the extra input circles show `recurrent-layer-activation`, which by then is the context that
  will feed the *next* step, not the one the displayed output was computed from.
- Canvas items (weight rectangles or neuron circles/links, error curve, graduations) are created once
  and afterwards only reconfigured or given new coordinates; nothing is destroyed and recreated per
  frame. They're rebuilt only when the topology or the view changes — note that switching view resizes
  the window, since each canvas is sized to its content (heatmap: cell grid; graph: `graph-geometry`,
  at most `*graph-row-gap*` px between layers and `*graph-height-max*` px in total).
- All Tk traffic stays in the window's own thread, which re-arms itself with `ltk:after`, because Ltk
  is not thread-safe: the REPL's training loop only mutates the network, never the widgets. Each
  refresh runs inside a `handler-case` that writes the condition into the window instead of opening a
  debugger in a background thread.

`(net som)` is a *flat* list of `neuron`, one per grid cell — structurally nothing like an mlp's list of
weight matrices — so the som viewer (section 7 of `gui.lisp`) is a parallel implementation (own
`som-viewer`/`som-snapshot` structs, `som-refresh`/`launch-som-gui`/`som-gui`), not a second
`gui-snapshot` branch bolted onto the heatmap/graph code. `(neuromuse-gui:gui some-som)` dispatches to it
automatically (`typep ... 'som`); `(neuromuse-gui:demo-som)` is the fake-data equivalent of `demo`. It
draws a `side x side` grid of cells (one per neuron, positioned by `2d`) shaded by *activity*, a row of
grey input circles above it, and a row of grey circles below showing the winning neuron's `output` —
plus a curve (reusing `build-error-plot`/`draw-error-plot` verbatim) tracing the winner's index over
time. Two things worth knowing if you touch this:
- "Activity" is read, not recomputed: `find-winner` already writes each neuron's distance-to-input into
  `(distance neuron)`, and its per-input weighted terms into `(output neuron)`, every time it's called
  (from `learn` during training, or from a REPL call like `pinson-som-winner`) — `gui-snapshot` just
  normalises `(distance neuron)` across all neurons (1.0 = winner, 0.0 = furthest) and reads
  `(output winner-neuron)` for the bottom row, rather than calling `find-winner` itself from the display
  thread, which would race the training thread's own writes to those same neuron slots. When computing
  the normalised min, do *not* pass `:initial-value 0.0` to the `reduce` finding the minimum distance —
  distances are never negative, so a 0.0 floor wins over every real distance and `(position min-d
  distances)` then never matches anything, leaving `winner` permanently `nil` (caught via `gui-snapshot`
  called directly and inspected, not via the Tk window itself — reading a live `ltk:label`'s text from
  a thread other than the GUI's own throws, since Ltk's output stream is bound only within that thread).
- Unlike `history-error` for the mlp, nothing in `som.lisp` accumulates a history of past winners, so the
  trace is built by the window itself: `som-refresh` (not `gui-snapshot`, which stays a stateless,
  side-effect-free read like its mlp counterpart) pushes each snapshot's winner index onto
  `(som-viewer-winner-history v)`, a field of the viewer struct — never written to the network itself.
  `rosom` inherits `som` but `(net rosom)` is `(content-neurons context-neurons)`, not a flat neuron
  list, so it has its own `gui-snapshot` method that just signals a clear error (caught by
  `som-guarded-refresh` same as any other) rather than silently misreading that structure.

`(net auto-assoc)` is a plain CL 2D array (`src/auto-assoc.lisp`), not a flat neuron list either, so the
auto-assoc viewer (section 9 of `gui.lisp`) -- since Dec. 2026 specialized on `memoire-associative`, so it also
opens for `hopfield` and every Hopfield variant, `activite-cellule` mapping each class's output to 0..1 (-1..1 for
`auto-assoc`, 0/1 or 0..1 for the Hopfields), and the curve showing the input-to-recall distance -- is its own
parallel implementation again (own
`auto-assoc-viewer`/`auto-assoc-snapshot` structs, `auto-assoc-refresh`/`launch-auto-assoc-gui`/
`auto-assoc-gui`). `(neuromuse-gui:gui some-auto-assoc)` dispatches to it automatically; `demo-auto-assoc`
is the fake-data equivalent of `demo`/`demo-som`. Simpler than the SOM viewer: no input row, no separate
output row — the whole grid *is* `(output source)`, the full reconstruction cell by cell, so a separate
output row would be redundant with it, and there's no "winner" concept to show an input row against
either (auto-assoc isn't competitive). The grid isn't necessarily square like a SOM's (`in-size` isn't
guaranteed to be a perfect square), so cell positions come from a generic `grid-shape` (rows/cols for
any N, not `2d`, which assumes a square). Below the grid, a curve (again reusing `build-error-plot`/
`draw-error-plot` verbatim) traces the reconstruction distance, `(euclidian (input source)
(output source))`, over time — accumulated by `auto-assoc-refresh` into `(auto-assoc-viewer-
distance-history v)`, same non-network-writing pattern as the SOM viewer's `winner-history`. Two things
worth knowing if you touch this:
- `learn` never writes `(output self)` — only `run-auto-assoc` does. Unlike the SOM viewer (where
  `find-winner`, called by `learn` during ordinary training, already refreshes `(distance neuron)`/
  `(output neuron)` as a side effect), a `learn`-only loop leaves the auto-assoc viewer showing nothing
  useful (`(output source)` stays at its initform, `nil`, so `gui-snapshot`'s `distance` is `nil` too,
  shown as "n/d"). The loop driving the network has to call `run-auto-assoc` itself from time to time —
  not a gap to fix, it matches how this was actually used in 2001 (see below): `run-aa` was *always*
  called explicitly to get the activation to look at, never implicitly during training.
- This isn't a toy architecture getting a GUI for the first time: a 180-cell `auto-assoc` (`ecarl180`)
  watched a dancer's movement live on stage in 2001 (*L'Écarlate*, Kasper T. Toeplitz/Myriam Gourfink,
  Ircam), fed over MIDI from [LabanOnLisp](https://github.com/FredVoisin/LabanOnLisp) — see
  [doc/auto-assoc-exemples.md](../doc/auto-assoc-exemples.md) for the full story. The reconstruction
  distance this viewer's curve plots is exactly the signal that performance watched continuously
  (`legacy/neuromuse-2001-concert/getmidi.lisp`'s `get-moment`, `*distances*`).

### Examples

`examples/` holds small, runnable demo scripts (load them after `(asdf:load-system :neuromuse)`):
`mlp-test.lisp` / `mlp-test2.lisp` (MLP backpropagation, e.g. learning XOR), `rmlp-test.lisp` (recurrent
MLP), `rmlp-elman-jordan.lisp` (Elman / Jordan / both on a delayed copy and a cycle replay, the table of
doc/rmlp-elman-vs-jordan.md), `ecarlate-sin1c.lisp` (replays `sin1C`, the 2001 recurrent MLP of *L'Écarlate*, from
its weights in `legacy/neuromuse-2001-concert/sin1C`; writes `img/ecarlate-sin1c-forme.svg`; doc/MLP-exemples.md
section 4), `4accel2mlp.lisp` / `AirLedZep.lisp` / `test-eurecom1804.lisp` (feeding real sensor/audio-derived
data into an MLP), and `testing.lisp` (bare UDP send/receive smoke test).
Data paths are relative to the neuromuse directory: in SLIME, `,cd` there first. These assume the `:neuromuse`
package is current (`(in-package :neuromuse)`) since they reference unqualified symbols like `make-mlp`.

## Code conventions in this repo

- Mixed French/English identifiers and comments throughout (e.g. `voisins` = neighbors, `apprentissage`
  = training, `chapeau mexicain` = Mexican hat) — this is original authorial style, not inconsistency to
  "fix."
- Heavy use of `#+lisp-implementation` reader conditionals for portability across SBCL/MCL/CMUCL/etc.
  When editing shared code, preserve the existing conditional structure rather than assuming SBCL-only.
  When adding genuinely new functionality, SBCL-only is acceptable since that's the actively used
  implementation.
- Several methods/macros are explicitly marked incomplete in comments (`src/perceptron.lisp`:
  "unfinished ?, see mlp"; the commented-out `save`-for-`som` in `src/som.lisp`; the shelved
  `copy-MLP`/`duplicate` and large commented-out blocks at the end of `src/mlp.lisp`) — don't assume
  commented-out code is dead weight to delete without checking whether it's a preserved reference
  implementation or explicitly-shelved WIP.
