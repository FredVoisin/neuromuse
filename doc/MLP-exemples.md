# MLP Examples: Training Multi-Layer Perceptrons with neuromuse

Detailed walkthroughs for `mlp` and `rmlp` (recurrent MLP). Split out of
[EXAMPLES.md](EXAMPLES.md), which now covers the general, architecture-agnostic workflow and
Tips & Tricks — see there for SOM-specific examples ([SOM-exemples.md](SOM-exemples.md)) and for
anything not specific to MLP.

## 1. Training an MLP on XOR

**File:** `examples/mlp-test.lisp`

XOR (exclusive OR) is a classic problem: given two binary inputs, output 1 if exactly one is 1, else 0. It's linearly inseparable, so a single-layer network fails—you need hidden units and backpropagation.

### The Data

```lisp
(defvar *xor-in*   '((0 0) (1 0) (0 1) (1 1)))
(defvar *xor-goal* '((0)   (1)   (1)   (0)))
```

Each input is a list (e.g., `(1 0)`), each goal is its target output.

### Build the Network

```lisp
(make-mlp xor 2 1 2)
```

Expands to:
```lisp
(defvar xor (make-instance 'mlp :in-size 2 :out-size 1 :hidden-sizes '(2)))
```

This creates a multi-layer perceptron with:
- 2 input neurons
- 1 hidden layer of 2 neurons
- 1 output neuron

### Configure Learning Parameters

```lisp
(let ((net xor))
  (setf (learn-fact net) 0.4
        (noise net) 0.1
        (verbose net) t
        (threshold net) 0.1
        (input net) (car *xor-in*)
        (goal net) (car *xor-goal*)))
```

- **`learn-fact`** (learning rate): Controls how much weights change per epoch. Default is 0.0 (no learning), so you must set it.
- **`noise`** (output noise): `logistic`'s `:noise` makes an output neuron return pure
  `(random 1.0)` noise with probability `noise` on every call (see `noise-value` in `src/maths.lisp`), it
  doesn't nudge gradients to help escape local minima. `temperature` (jittering the *weights* a little
  during training, see [temperature.md](temperature.md)) is the one that actually helps with that — see the box below.
- **`verbose`**: Print progress during training.
- **`threshold`**: Stop training when error drops below this.
- **`hidden-fun`** / **`out-fun`** (transfer functions of the hidden layers / of the output, `#'logistic`
  by default): `#'logistic`, `#'relu`, `#'softplus` (the smooth relu) or `#'linear`. Give them to
  `make-mlp` (or `make-rmlp`) after the hidden layer sizes, written `relu`, `'relu` or `#'relu`:
  `(make-mlp net 3 1 8 8 :hidden-fun relu :out-fun logistic)`; or set them later with `setf`,
  e.g. `(setf (hidden-fun net) #'relu)`. `make-mlp` also takes `:slope` and `:biais` (below):
  `(make-mlp net 3 1 8 8 :hidden-fun relu :slope 0.5 :biais t)`.
- **`slope`** / **`out-slope`**: the slope of the hidden layers / of the output. `slope` is 1.0 by
  default, whatever the function (with the default `logistic`, that is σ(x)); `out-slope` is `nil` by
  default, and the output then uses `slope`, so 1.0 too. The slope divides in `logistic` (σ((x − thresh)/slope): a
  smaller slope is steeper) but multiplies in `relu`, `softplus` and `linear`. When the hidden layers and
  the output use different functions, set `out-slope`: otherwise changing `slope` changes the output
  the opposite way (with relu hidden layers and a logistic output, the two effects cancel for one hidden
  layer). With the default initial weights (±0.5), a steeper `logistic` (slope 0.25) learns much faster
  than slope 1.
- **`biais`**: biases of the hidden cells. `nil` by default (no biases, as since 1999); `(setf (biais net)
  t)` gives each hidden cell a bias, starting at zero and learnt like a weight. They are kept apart from
  `net`, one list per hidden layer, so the weight matrices keep their shape. The output layer has no bias.

### Train the Network

```lisp
(let ((net xor) (in *xor-in*) (goal *xor-goal*) (e 999999))
  (loop until (< e (threshold net))
        do (loop for i from 0 to (- (length in) 2)
                 do (setf (input net) (nth i in)
                          (goal net) (nth i goal))
                    (learn net)
                    (setf e (current-error net))
                    (format t "~&epoch ~S, e = ~S" (epoch net) e))))
```

- **`learn`**: One forward pass + one weight update (one step of backpropagation). Returns `net` itself
  -- the same `learn` generic function as SOM/ROSOM/perceptron (see the note below), not the error;
  read the error for the step off `(current-error net)` afterward.
- **`epoch`**: Number of training iterations so far.

*Note on return values:* every architecture's "one learning step" is the same generic function,
`learn` -- `mlp`/`rmlp`, `som`/`rosom`, `perceptron` -- and it returns only the network instance
itself, so any call can be dropped straight into another function (`(f (learn net))`,
`(f (learn som))`, ...). Whatever numeric feedback that step produced lives on the instance instead:
`(current-error net)` for the step just taken, `(history-error net)` for everything accumulated so far
(pushed newest-first) -- `learn` itself doesn't push onto `history-error`; that's still up to
the caller, as in the loop above. (`train-perceptron` is a different kind of function -- a multi-epoch
driver, like `train-pinson-som` for a SOM, that calls `learn` once per stimulus internally -- not
another name for the same one-step primitive.)

*Note:* The inner loop bound `(- (length in) 2)` visits only 3 of 4 patterns per epoch (a quirk to know about if comparing curves).

### Test the Result

```lisp
(dolist (input *xor-in*)
  (setf (input xor) input)
  (run-mlp xor)
  (format t "~S : ~S~&" input (apply #'round (output xor))))
```

- **`run-mlp`**: Forward pass only (no learning).
- **`output`**: Result after forward pass, a list like `(0.98)` or `(0.02)`.
- **`round`**: Convert to nearest integer.

Expected output:
```
(0 0) : 0
(1 0) : 1
(0 1) : 1
(1 1) : 0
```

In practice this "expected output" isn't reliable as the code stands above — see the investigation below.

### Why the "expected output" isn't reliable, and how the README's Quick Start fixes it

*The following is Claude's (Anthropic's AI coding assistant) investigation and fix, done at Fred's
request after the README's own XOR Quick Start turned out to be flaky in the same way. Fred's own,
more general fix — described at the end — is still to come.*

Running the training loop above (or the near-identical one in `examples/mlp-test.lisp` and the
README's original Quick Start) with a fresh random seed each time, and checking the final predictions
against the XOR truth table, essentially never actually reproduces `(1 1) : 0`. Two separate problems
compound here:

**1. The stopping criterion only checks the easiest pattern.** The README's original Quick Start used
`(loop ... minimize e ... until (< e (threshold net)))` — `e` is the *smallest* per-pattern error seen
in the epoch, so the loop stops the moment the easiest pattern (usually `(0 0)`, which many random
initial weight sets already get roughly right) drops below the threshold, whether or not the other
three have learned anything. Switching to `maximize e` (stop only once the *worst* pattern is below
threshold, which is what "converged" should actually mean) doesn't fix it either — tested over 20,000
epochs, it simply never converges, for any of several random seeds tried.

**2. Two hidden units, no noise, fixed presentation order: XOR's classic local minimum.** Whatever the
stopping rule, an even more direct experiment shows the real obstacle: train a network for a large
fixed number of epochs (20,000), cycling through the 4 patterns in the same order every time, with no
`temperature` jitter, and print the raw outputs instead of rounding them. Tried across 7 different
`sb-ext:seed-random-state` seeds (1, 2, 3, 7, 42, 99, 123) with 2 hidden units, and again across 8 seeds
(same list plus 2024) with 3 — checked in both cases to actually produce distinct initial weight
matrices, not a seeding artifact — *every single run* gets `(0 0)` confidently right and then gets
stuck: `(1 1)` never moves far from ~0.5 (as close as 0.50 to as far as 0.57, but never near 0), and in
about half the runs `(1 0)` and `(0 1)` additionally end up with near-identical outputs, meaning the
network can no longer tell the two apart at all. Adding the third hidden unit alone didn't change this
picture. This is the well-documented "XOR local minimum": plain gradient descent in a fixed presentation
order is prone to converging to a saddle point that is symmetric under swapping the two inputs — which
XOR's own truth table is invariant under, so the fixed point is a genuine attractor, not just bad luck.
More epochs alone don't help once a run is caught in it.

**The fix** used in the README's Quick Start (verified to reproduce byte-for-byte across independent
runs, taking well under a second): a third hidden unit, a little synaptic noise via `temperature` during
training to perturb the network out of the symmetric saddle, a fixed number of training epochs instead
of a per-epoch error threshold, and a seeded random state so the exact same run — and the exact promised
output — happens every time on SBCL:

```lisp
(setf *random-state* (sb-ext:seed-random-state 123))
(make-mlp xor 2 1 3)
(setf (learn-fact xor) 0.4
      (temperature xor) 0.05)
(dotimes (epoch 20000)
  (dotimes (i (length *xor-in*))
    (setf (input xor) (nth i *xor-in*)
          (goal xor) (nth i *xor-goal*))
    (learn xor)))
(setf (temperature xor) 0)  ; run-mlp jitters weights by temperature too — turn it off before testing
```

Of 10 seeds tried with 3 hidden units and `temperature .05`, 4 converged correctly and 6 didn't — seed
`123` is simply one of the ones that does, picked and hard-coded for reproducibility, not because 3
hidden units reliably solves the underlying problem in general.

**Still open — Fred's solution, to follow:** the stopping criterion itself needs a proper fix, checking
error aggregated over *all* four patterns (worst-case or mean) rather than a single one. The plan is to
make the stopping test itself a caller-supplied argument — a lambda closing over whatever `mlp` accessors
it needs (`history-error`, `epoch`, a fresh forward pass per pattern, ...) — so different stopping
strategies can be tried and compared directly, rather than baking one fixed (and, as shown above, not
even self-consistent) rule into the training loop.

### Watching it train live: neuromuse-gui and the noisy-XOR demos

`examples/xor-noisy-train.lisp` and `examples/xor4-noisy-train.lisp` train on XOR (and its 4-input
variant) with slightly noisy inputs and a pause between trials — made to be watched, not run silently.
Pair either with the `neuromuse-gui` window (see `src/gui.lisp`), and run the training loop in its own
thread so the REPL stays free.

`neuromuse-gui` is its own ASDF system, `neuromuse/gui`, kept separate so the core library never
depends on Ltk — load it once per session, *after* `:neuromuse` itself, and before the first
`neuromuse-gui:...` call, or you'll get `Package "NEUROMUSE-GUI" not found`. Needs Tk itself installed
(Debian/Ubuntu: `sudo apt install tk`):

```lisp
(ql:quickload :ltk)                  ; once per session; needs Tk installed, see above
(asdf:load-system "neuromuse/gui")   ; note the string, not a keyword -- see src/gui.lisp

(load "examples/xor4-noisy-train.lisp")
(neuromuse-gui:gui 'xor4 :view :graph)
(mk-process "train-xor4" #'train-xor4-noisy)
```

<p align="center">
  <img src="../img/XOR4.png" alt="neuromuse-gui watching a 4-2-1 network train on XOR4, next to the SLIME REPL that launched it" width="700"><br>
  <sub>The graph view tracking a 4-2-1 network training on XOR4, launched from SLIME with <code>mk-process</code> so the REPL stays free to adjust <code>latence</code> or set <code>*stop*</code> mid-run.</sub>
</p>


The screenshot below illustrates a critical challenge in training robust neural networks for XOR: decision boundary stability under noise.
Apart the clean convergence after 10,000 epochs with error dropping to 0.0, we got for input [1 1] the activation output 0.05741880, which is correctly near 0, but the simple noisy condition [1 0], represented as [0.9 0.1 0.8 0.2] makes 0.43895775 when it should stay near 0. This may question the stop criteria, or the architecture, such as adding a hidden unit (see above), or increasing the slope of the output neuron. Or even other solutions, depending on the context, **situated**.

<p align="center">
  <img src="../img/XOR4b.png" alt="About challenges with XOR4 trained with noise" width="700"><br>
  <sub>Epoch 10000, error at 0 — yet a noisy version of [1 0] activates far from the trained, noise-free [1 1 1 1] response.</sub>
</p>

---

## 2. Accelerometer Data (6D Input)

**File:** `examples/mlp-test2.lisp`

For problems with more inputs, the structure is identical—just change the data and network shape.

```lisp
(defvar *accel-in*   '((0.1 0.2 0.0 ...) ...))  ;; 6-dimensional vectors
(defvar *accel-goal* '((1) (0) (1) ...))        ;; Binary labels (e.g., "gesture detected")

(make-mlp accel 6 1 8)  ;; 6 inputs → 8 hidden → 1 output
```

All training/testing code above applies unchanged. Swap in accelerometer data, resize the network, and you're training a 6D classifier.

---

## 3. Recurrent MLP (rMLP)

Recurrent networks have feedback connections, letting them process temporal sequences. `make-rmlp`
takes, after the input and output sizes, what is fed back, then the hidden layer sizes:

```lisp
(make-rmlp rnet 2 2 0 4)           ;; Elman: hidden layer 0 (size 4) fed back
(make-rmlp jnet 2 2 :sortie 4)     ;; Jordan: the output fed back
(make-rmlp ejnet 2 2 (0 :sortie) 4) ;; both
```

Train on a sequence (a list of frames, here 2 values each), predicting the next frame:

```lisp
(let ((net rnet))
  (setf (learn-fact net) 0.3)
  (loop for (x next) on sequence while next
        do (setf (input net) x
                 (goal net) next)   ;; predict the next step
           (learn net)))
```

The context is carried from one step to the next, so the frames must come in order, and the context
should be reset to zeros between two sequences. The recurrent connections let the network "remember"
recent inputs (Elman) or what it predicted (Jordan). See [mlp-recurrents.md](mlp-recurrents.md) (in
French) for the variants, context decay and teacher forcing, and
[rmlp-elman-vs-jordan.md](rmlp-elman-vs-jordan.md) for the memory tests.

---

---

## 4. A worked example: the slow form of *L'Écarlate* (2001)

*L'Écarlate*, by Kasper T. Toeplitz and Myriam Gourfink, premiered on 7 June 2001 at Ircam (Agora
festival). Two networks of the 2001 version of neuromuse played in it, on Fred Voisin's own PowerBook G3
under MCL, from which he played on stage with the recurrent MLP, while Laurence Marthouret notated the
dance live on the interface of [LabanOnLisp](https://github.com/FredVoisin/LabanOnLisp) (LOL), on
another computer: the
auto-associative memory `ecarl180`, which measured how far each moment of dance stood from learned
situations (see [auto-assoc-exemples.md](auto-assoc-exemples.md#4-a-worked-example-choreographic-pattern-analysis-lécarlate-2001)),
and a recurrent MLP, `sin1C`, which drove the sound. The code of the concert is kept in
[`legacy/neuromuse-2001-concert/`](../legacy/neuromuse-2001-concert/).

*L'Écarlate on stage, Ircam, June 2001.*

<img src="../img/lecarlate-performance.png" alt="Two dancers in grey and pink on a white stage; behind them, two people at laptops" width="460">

### The network

*The multilayer perceptron of L'Écarlate, drawn in 2001: inputs from the dance network plus the
recurrent input, the last hidden layer fed back to the input, three outputs (frequency, amplitude,
duration).*

<img src="../img/ecarlate-sin.png" alt="Layered graph of the 2001 network, coloured weights on black; labels: INPUT from dance NN, recurrent input, to input, OUTPUT (freq, amp, dur)" width="300">

`sin1C` was an instance of the 2001 class `MLPJ`: 4 inputs, four hidden layers of 10, 10, 8 and 8
cells, 3 outputs, trained for 4120 epochs. Its inputs came from the dance, plus the context: the
activation of its last hidden layer (`:recurrent-layer 3`, 8 cells), fed back at the next step. In
today's terms that is an Elman network; its shape would be `(make-rmlp sin 4 3 3 10 10 8 8)`. The
three outputs were sent over MIDI:

| Output | Drives |
|---|---|
| 1 | the frequency (controller 1, channel 1) |
| 2 | the amplitude of the audio signal: a value read in the table of the dancer's deviations (*écarts*, received from [LabanOnLisp](https://github.com/FredVoisin/LabanOnLisp)), sent on 74 controllers |
| 3 | the duration of the step, from 1 to 20 seconds, before the network is run again |

The piece lasts 1200 seconds: the network is run about a hundred times, and its third output sets the
pace. In the concert scripts that survive (`run-ecsin.lisp`, `run-ecsin2.lisp`, `run-ecsinII.lisp`),
the network is played in a loop on its own outputs: its input is a constant (0.05) followed by its
three previous outputs. Feeding the output back as input is what a Jordan network does; there it was
done by the loop, outside the network, where today's `rmlp` can do it inside, with `recurrent-layer`
set to `(3 :sortie)` (see [mlp-recurrents.md](mlp-recurrents.md), in French). The dance acted on the sound
through the deviation table, and through `*TEMP*`, noise added to the context before each step: in
`run-ecsin2.lisp`, a second network, `sin2C`, gets that noise from the distances measured by
`ecarl180`. `run-ecsinII.lisp` runs 74 such networks, one per sine (`sin1C` to `sin74C`); only `sin1C`
was saved.

### Replaying it today

`sin1C` is saved in the 2001 format, which today's neuromuse does not read.
[examples/ecarlate-sin1c.lisp](../examples/ecarlate-sin1c.lisp) reads only its weights and redoes the
2001 forward pass (a logistic of threshold 1 on every layer, double precision), following the loop of
`run-ecsin.lisp` without noise:

```lisp
(load "examples/ecarlate-sin1c.lisp")
(rejouer-sin1c)                                   ; one (end-time duration y1 y2 y3) per step
(ecrire-svg-sin1c "img/ecarlate-sin1c-forme.svg") ; the chart below
```

*The three outputs of `sin1C` over the 20 minutes of the piece, replayed without noise; each value
holds until the next step.*

<img src="../img/ecarlate-sin1c-forme.svg" alt="Three step charts over 20 minutes. Frequency: about 0.1 until 8 minutes, jumps to about 0.65 around 9 minutes, then to about 0.95 around 18 minutes. Amplitude value: rises from 0.2 to about 0.85 at 9 minutes, then falls slowly and drops to about 0.1 at 18 minutes. Step duration: about 17 seconds, then 14, then drops to 4 seconds after 18 minutes" width="560">

97 steps. Left to itself, the network draws a form in three parts: about 8 minutes of slow change with
long steps (17 s), a rise of frequency and amplitude around 9 minutes, then a long plateau whose
amplitude slowly falls, and a last change around 18 minutes, where the steps shorten to 4 seconds. On
stage, the noise driven by the dance and the deviation table bent this trajectory; the replay shows
only what the network had learnt.

## Further Reading

- See `src/mlp.lisp` for the full MLP implementation and docstrings.
- See [EXAMPLES.md](EXAMPLES.md) for the general, architecture-agnostic workflow and Tips & Tricks.
- See [SOM-exemples.md](SOM-exemples.md) for Self-Organizing Maps.
- See [PHILOSOPHY.md](../doc/PHILOSOPHY.md) for the conceptual framework.
