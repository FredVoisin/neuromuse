[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24768801.svg)](https://doi.org/10.5281/zenodo.24768801)
[![ORCID](https://img.shields.io/badge/ORCID-0000--0002--7879--5304-A6CE39?logo=orcid&logoColor=white)](https://orcid.org/0000-0002-7879-5304)

# neuromuse

**Artificial neural networks for music and artistic production with real-time applications** (since 1999)

----
*Les lecteurs francophones peuvent commencer par lire [PHILOSOPHY.fr](doc/PHILOSOPHY.fr.md).*

## Overview

Neuromuse is a Common Lisp library for designing and training artificial neural networks tailored to creative and research contexts. Originally developed by Fred Voisin at IRCAM to explore how symbolic neural systems could serve contemporary music composition, the project combines rigorous machine learning fundamentals with an artist's sensibility for real-time applications.

Rather than optimizing for raw computational speed, neuromuse prioritizes **clarity, adaptability, and artistic control**. Its architectures (multilayer perceptrons, recurrent networks, self-organizing maps, associative memories, a small transformer) are kept intentionally simple so that both artists and researchers can understand the internal mechanisms, train networks live in a REPL, and integrate them into their work—whether that's generative composition, gesture-to-sound mapping, or live performance.

### Why neuromuse?

Traditional AI frameworks treat neural networks as black boxes to be optimized. Neuromuse inverts that: the *process* of learning and adaptation is itself the artwork, observable and controllable at every step. This philosophy emerged from Fred Voisin's work with choreographers and composers who needed systems that could:

- Learn from real human gesture and movement in real time
- Adapt to incomplete, contradictory, or intuitive input without requiring perfect labeling
- Remain interpretable—understand *why* a network makes a decision, or not
- Run on modest hardware (historically, a 68030 or PowerPC laptop; today - in 2026, even an iPhone 5s via neuromuse-ios)
- It's opensource, no dependencies, diy

<p align="center">
  <a href="https://norvig.com/lispy.html"><img src="img/lisplogo_fancy_256.png" alt="Caution: made with secret alien technology (Lisp logo by Conrad Barski, public domain)" width="96"></a>
</p>

## Table of Contents

1. [FAQ](#faq)
2. [Quick Start](#quick-start)
3. [Requirements](#requirements)
4. [Documentation](#documentation)
5. [Available Architectures](#available-architectures)
6. [What's New](#whats-new)
7. [Contributing & TO-DO](#contributing--to-do)
8. [Contributors](#contributors)
9. [License](#license)

## FAQ

- **Can I use this for real-time music applications?**  
Yes. It was built to play live in concert. The list-based matrix code is ~40× faster than GPU-accelerated alternatives at neuromuse's actual network sizes (see the benchmark in [examples/benchmark-mgl-mat.lisp](examples/benchmark-mgl-mat.lisp)).

- **Can I use this for teaching AI?**  
Yes, you can. Freely. Suggestions and contributions are welcome! Even if you don't trust your computer (on what computer experiments can and cannot show, see Peitgen, Jürgens & Saupe, [*Chaos and Fractals*, p. 37](https://doi.org/10.1007/b97624)).

- **Is the documentation only in code comments?**  
Historically, yes, and also by nature (see below: Why Lisp?). We're actively expanding it. Start with a 5-minute read of [PHILOSOPHY.md](doc/PHILOSOPHY.md) to understand the mindset, then dive into [EXAMPLES.md](doc/EXAMPLES.md).

- **Who is we?**  
Since Sept. 27, the 'we' above is Fred - the author - with the help of claude.ia (Anthropic). Collaborators are welcome! To avoid confusion, the AI generated parts of the documentation or of the code are flagged or mentioned as being AI-generated. The [legacy code](https://github.com/FredVoisin/neuromuse/tree/master/legacy) which is the reference has been learned by claude.ai under the supervision of the author who ensures that all contributions are relevant and amended when needed. Fred knows from experience that AI can assist in exploring and working with complex systems like neuromuse — whether they grow large or stay small.

- **Why Lisp?**  
Because it's the second mother language of the author, learned at Ircam underground when the last was on the roof, but not only. In Lisp, code and data share the same structure: a function call such as `(+ 1 2)` is simply a list, which a program (a list) can build, inspect or rewrite before evaluating it. This property, called homoiconicity, comes from Church's [Lambda Calculus](https://plato.stanford.edu/entries/lambda-calculus/) and [McCarthy's Lisp](https://www-formal.stanford.edu/jmc/recursive.html). It makes it natural to treat activation functions, learning rules, and even the shape of a network as objects one can compose and reshape while the system is learning. We hope to develop this property further, which allows code to observe and generate itself. Incidentally, this also makes the code its own documentation.

- **Is `rmlp` Elman or Jordan?**   
Elman by default: its recurrent feedback comes from a hidden layer's activation. Since December 2026 it can also feed back the output (Jordan), or both. See [doc/rmlp-elman-vs-jordan.md](doc/rmlp-elman-vs-jordan.md) for structural and behavioral tests of each, and [doc/mlp-recurrents.md](doc/mlp-recurrents.md) (in French) for the settings. This question because the loops levels could be confusing while digging ;)


## Quick Start

### Install

1. Clone the repository:
   ```bash
   git clone https://github.com/FredVoisin/neuromuse.git ~/projects/neuromuse
   ```

2. Make it visible to ASDF. Link it to Quicklisp's `local-projects`:
   ```bash
   ln -s ~/projects/neuromuse ~/quicklisp/local-projects/neuromuse
   ```
   (or see [INSTALLATION.md](doc/INSTALLATION.md) for alternative setup)

3. Start Emacs + SLIME and load the system. The symlink alone isn't enough the first time —
   Quicklisp caches which systems live under `local-projects/` and won't see the new symlink until
   that cache is rebuilt, so `(ql:quickload :neuromuse)` on its own fails with `System "neuromuse" not
   found` right after step 2. Run `(ql:register-local-projects)` once to rebuild it, then quickload:
   ```lisp
   (ql:register-local-projects)   ;; only needed once after the symlink is created/moved
   (ql:quickload :neuromuse)
   (in-package :neuromuse)
   ```

### Train an MLP on XOR in 30 seconds

XOR is the canonical test: a simple problem that proves backpropagation and hidden layers actually work.
With only 2 hidden units and a fixed presentation order, plain backprop on XOR is a textbook case for
getting stuck in a symmetric local minimum — the snippet below seeds the random state, uses 3 hidden
units, and jitters the weights a little (`temperature`) during training to reliably escape it; see
[EXAMPLES.md](doc/EXAMPLES.md) for the unabridged story, including what goes wrong without these.

```lisp
;; 1. Define training data
(defvar *xor-in*   '((0 0) (1 0) (0 1) (1 1)))
(defvar *xor-goal* '((0)   (1)   (1)   (0)))

;; 2. Build a 3-hidden-unit network (2 inputs → 3 hidden → 1 output).
;;    Seeding the RNG makes this reproduce the exact output below, on SBCL,
;;    every time.
(setf *random-state* (sb-ext:seed-random-state 123))
(make-mlp xor 2 1 3)

;; 3. Configure and train: learn-fact is the learning rate, temperature a
;;    little synaptic noise that helps backprop escape XOR's local minima.
(setf (learn-fact xor) 0.4
      (temperature xor) 0.05)

(dotimes (epoch 20000)
  (dotimes (i (length *xor-in*))
    (setf (input xor) (nth i *xor-in*)
          (goal xor) (nth i *xor-goal*))
    (learn xor)))

;; 4. Test (temperature back to 0 first, or run-mlp would jitter the weights
;;    it reads)
(setf (temperature xor) 0)
(dolist (input *xor-in*)
  (setf (input xor) input)
  (run-mlp xor)
  (format t "~S → ~S~&" input (apply #'round (output xor))))
```

Expected output: `(0 0) → 0`, `(1 0) → 1`, `(0 1) → 1`, `(1 1) → 0`. Runs in well under a second.

For a full walkthrough and more examples, see [EXAMPLES.md](doc/EXAMPLES.md).

## Requirements

- **SBCL** 2.0+ ([http://www.sbcl.org](http://www.sbcl.org))
- **Quicklisp** ([https://www.quicklisp.org](https://www.quicklisp.org)) — fetches `:prove` for the test suite
- **Emacs + SLIME** (recommended for interactive development; see [INSTALLATION.md](doc/INSTALLATION.md) for details)

## Documentation

- **[PHILOSOPHY](doc/PHILOSOPHY.md)** ([français](doc/PHILOSOPHY.fr.md)) — Why neuromuse exists (Nice 2005 presentation)
- **[INSTALLATION](doc/INSTALLATION.md)** — Environment setup, Emacs/SLIME workflow, troubleshooting
- **[EXAMPLES](doc/EXAMPLES.md)** — Detailed walkthroughs: XOR, accelerometer data, custom problems
- **[FORMATS](doc/formats.md)** — Trace, save, read, write neural nets
- **[HISTORY](doc/HISTORY.md)** — 25 years of development, key collaborations, artistic applications
- **[GALLERY](doc/GALLERY.md)** — Visual history: early experiments, performances, research projects
- **[PUBLICATIONS](doc/PUBLICATIONS.md)** — Academic papers and references
- **[All documents](doc/README.md)** — A guide to every document in `doc/`, with dates

## Available Architectures

Every network is a subclass of `ann` (`src/neuromuse-main.lisp`), except `neuron`, the single cell the maps are built
from. Files are in `src/`.

**Supervised and recurrent networks**

| Class | File | Derives from | What it is |
|---|---|---|---|
| `perceptron` | `perceptron.lisp` | `ann` | Single-layer classifier (the 1999 program). Rosenblatt's rule (default) or the margin perceptron of Calcraft et al. 2009 (`:regle :calcraft`), far more robust to noisy inputs ([doc](doc/perceptron.md), in French) |
| `mlp` | `mlp.lisp` | `ann` | Multi-layer perceptron, backpropagation. Transfer functions `logistic` (default), `relu`, `softplus`, `linear`; separate hidden and output slopes; optional hidden biases ([examples](doc/MLP-exemples.md)) |
| `rmlp` | `mlp.lisp` | `mlp` | Recurrent MLP: hidden layers fed back at the next step (Elman, default), the output (Jordan), or both; context decay, teacher forcing ([doc](doc/mlp-recurrents.md), in French; [test](doc/rmlp-elman-vs-jordan.md)) |
| `transformer` | `transformer.lisp` | `ann` | Small decoder: causal multi-head self-attention (Vaswani et al. 2017), pre-layer normalization, sinusoidal positions; sliding window for live use |
| `lenet` | `cnn.lisp` | `cnn` | Convolutional network trained by backpropagation (LeCun's family): causal or centred, dilated, strided convolutions, pooling, 1D or 2D |
| `neocognitron` | `cnn.lisp` | `cnn` | Fukushima 1980, unsupervised: S and C cell layers, shift-invariant recognition |

`cnn` is the common parent of `lenet` and `neocognitron`; its architecture is data (a readable list of layers), so a
program can generate and mutate it.

**Self-organizing maps**

| Class | File | Derives from | What it is |
|---|---|---|---|
| `som` | `som.lisp` | `ann` | Kohonen map: square or hexagonal grid, bounded or toroidal, several input-space and grid distances ([examples](doc/SOM-exemples.md), [distances](doc/som-distances.md)) |
| `rosom` | `rosom.lisp` | `som` | Recurrent oscillatory SOM (Kaipainen & Ilmonen 2003): a content map and a context map whose winners synchronize over time; `:model :kaipainen-2003` follows the 2003 paper (phase context, period detection: the cells learn the period of the input); `:model :kaipainen-1997` follows Kaipainen, Papadopoulos & Karhu 1997 (partly validated: with noise on the weights it entrains toward the data period) |
| `rsom` | `rsom.lisp` | `som` | Recurrent SOM (Varsta et al. 1997, Koskela et al.): each cell integrates its difference to the input with a leak, so a cell stands for a recent past rather than a single frame; leak 1 is the plain `som` ([doc](doc/rosom-et-rsom.md) for both, in French) |

`som` also has optional modes on the same class: STDP on its input synapses (multiplicative or additive rule),
comparison of the weights with a trace of past inputs (the map sees the order of recent events), and
integrate-and-fire response (`:reponse :potentiel`).

**Associative memories** (common parent class `memoire-associative`, `hopfield.lisp`; [doc](doc/memoires-associatives.md), in French)

| Class | File | Derives from | What it is |
|---|---|---|---|
| `auto-assoc` | `auto-assoc.lisp` | `memoire-associative` | Linear auto-associator trained by the delta rule (2001), pluggable learning rule; its reconstruction distance is a novelty detector, used live on stage in 2001 ([story](doc/auto-assoc-exemples.md)) |
| `hopfield` | `hopfield.lisp` | `memoire-associative` | Classic Hopfield net: Hebbian learning, threshold recall |
| `hopfield-creux` | `hopfield.lisp` | `hopfield` | Perceptron learning rule and sparse "small-world" connectivity: far beyond Hebb's 0.138 N capacity (Calcraft, Adams & Davey 2009) |
| `hopfield-sequence` | `hopfield.lisp` | `hopfield-creux` | Asymmetric Hebbian rule: each pattern recalls the next, so a sequence is replayed (Sompolinsky & Kanter 1986) |
| `hopfield-moderne` | `hopfield.lisp` | `hopfield` | Dense associative memory: recall is an attention layer over the stored patterns (Krotov & Hopfield 2016; Ramsauer et al. 2021) |
| `hopfield-boltzmann` | `hopfield.lisp` | `hopfield` | Stochastic recall at a temperature, optional annealing (Hinton & Sejnowski 1985) |
| `hopfield-continu` | `hopfield.lisp` | `hopfield` | Hopfield 1984: graded outputs between 0 and 1, continuous dynamics, learned fixed points |

**Not networks, but built on them**
- `observateur` (`observateur.lisp`, the `:observateur` mode of `agent`) — the *information dynamics* of any network as it plays
  (Abdallah & Plumbley 2009): surprise, uncertainty and predictive information of its successive states (SOM winners,
  decisions, recalled memories), in real time or over a whole sequence; it listens to notes, frames or another
  network over OSC and sends its surprise back; a network can also carry its own observers and observe itself
  ([doc](doc/dynamique-information.md), in French).
- `agent` (`agent.lisp`, not an `ann`) — a container that embeds several networks and passes its settings down to
  them (temperature, noise, verbosity...), from the REPL or over OSC.

All of them share the same conventions: `learn` makes one step and returns the network, networks can be traced
(`trace-activation`), drawn as graphs (`write-dot`, Graphviz) and, for MLP, SOM and the associative memories, watched
live in the Ltk window. MLP, SOM and transformer networks can be driven in real time over UDP or Open Sound Control
(the transformer frame by frame, in a sliding window).

## What's New

**December 2026** — New architectures: **associative memories** with a common parent class (the historical `auto-assoc` and `hopfield` of 2001, plus five Hopfield variants: perceptron-rule with small-world sparse connectivity, sequence memory, modern dense memory whose recall is an attention layer, stochastic Boltzmann, continuous), all with tests, see ([doc](doc/memoires-associatives.md), in French).
- **convolutional networks** (`cnn`: LeNet and neocognitron). The transformer is now served over UDP and OSC. New `agent` class (networks bundled with their settings, controllable over OSC) and an information-dynamics observer (Abdallah & Plumbley 2009).
- **`make-mlp`, `make-rmlp`**: transfer functions as options (`:hidden-fun`, `:out-fun`, e.g. `(make-mlp net 3 1 8 8 :hidden-fun relu)`), `:slope`, and `:biais` (one bias per hidden cell, learned like a constant input). Without options, behavior is unchanged bit for bit.
- **`learn`, `run-mlp`**: exact derivatives computed from the weighted sums and now taking `slope` into account (checked against finite differences). The logistic derivative no longer vanishes when the output rounds to 1.0. `run-mlp` now applies the slope to hidden layers too, and `out-slope` sets the output slope separately. Fixed: `learn` read the wrong layer from the third hidden layer on.
- **`rmlp`**: feedback from the output (Jordan) or both (Elman + Jordan), with damping and teacher forcing; `run-mlp` right after `learn` replays the same step instead of advancing the memory twice; a saved `rmlp` now reloads.
- **`maths.lisp`**: `softplus`; `logistic`, `sigmoide` and `boltzmann-distr` no longer overflow (including Boltzmann annealing at low temperature); `cosine` no longer collapses at small angles; entropy rate and predictive information rate recomputed from observed transitions and the stationary distribution.
- `som`: optional STDP. `perceptron`: margin rule (`:calcraft`). MIDI file writing.
- **State of a network at each step** (`info`, `info-mesures`, `info-max` on every network): binary entropy, spread, activity and saturation of each layer, recorded after each `run` and `learn` when asked for, read by the agent that embeds the network ([doc](doc/info-etat.md), in French). Off by default; learning and play are unchanged bit for bit.
- **Observers**: `observateur` is now a mode of `agent` (`(make-agent :mode :observateur)`), and any network can carry its own observers (`ajouter-observateur`), which measure the surprise, uncertainty and predictive information of its states at each step: a network that observes itself ([doc](doc/dynamique-information.md), in French). The generic `symboliser` turns an event or a network into a symbol. The pure information-theory code (information dynamics, layer measures) now lives in `src/information.lisp`.
- **`temperature` and `noise`** replace `net-temp` and `temp` in every class and in `agent`: temperature acts on the connections, noise on the outputs ([doc](doc/temperature.md), in French). **The old names are gone**: v2026.12.2 is the last backward-compatible release. `tools/convertir-temp.lisp` converts networks saved by earlier versions.

**October 2026** — Major updates : architectures and methods (learn, etc) generalized and unified. New architectures. Matrix computation optimized. Neural nets explicitely as graphs, with export to .dot ([graphviz](https://graphviz.org/)) format. OpenSoundControl layer.

**Sept 2026** — Perceptron added with demos, MLP demos, Ltk-based GUI looking like legacy versions.

**July 2026** — The project has been reorganized as a proper ASDF system with:
- Code moved into a dedicated `:neuromuse` package
- Proper directory layout: `src/`, `tests/`, `examples/`, `doc/`
- Long-standing bugs fixed: instance saving, network constructors, UDP SOM input
- A real test suite (using `:prove`)


## Contributing & TO-DO

Open issues and PRs welcome. Known items:

- Adapt spiking models
- High level human like grammar for designing (on the way)
- Genetic Programing (on the way)
- Graphical representions of transformers' net  
- Investigate GPU optimization under modern CUDA (previous attempts hit platform limits - outdated Nvidia GPU on good old ROG laptop)

## Contributors

neuromuse was written by Fred Voisin ([ORCID 0000-0002-7879-5304](https://orcid.org/0000-0002-7879-5304)), together with collaborators over the years
(details in [HISTORY.md](doc/HISTORY.md#key-collaborators)):

- **Robin Meier** — [composer](https://robinmeier.net), Max/MSP specialist, co-author of foundational papers, pieces of code and art works.
- **Arshia Cont** — [real-time music systems researcher](https://forum.ircam.fr/article/metronaut-arshia-cont/) (Ircam, Antescofo);  LSTM experiments in Pure Data ([Cirm](https://www.cirm-manca.org/), 2004)
- **Ali Momeni** — [music technology developer](https://alimomeni.net)
- **John MacCallum** — [composer at CNMAT](https://cnmat.berkeley.edu/node/7608), C and Java implementations of the ROSOM agent (2008)
- **Cyrille Henry** — [chdh](https://chdh.net); inspiration and so small and beautiful Pd patches
- **Myriam Gourfink** — [choreographer](https://www.myriam-gourfink.com), first major artistic collaborator
- **Kasper T. Toeplitz** — [composer](https://www.sleazeart.com), co-author of "Taire" (Centre National pour la Danse, 2001) and "L'Écarlate" ([Ircam](https://www.ircam.fr/), 2001)
- **Myriam Gourfin** - [choreograph](https://www.myriam-gourfink.com/), co-author of "Taire" and "L'Écarlate"
- **Jean-Luc Hervé** — [composer](https://jeanlucherve.com), ROSOM experiments in art work "Amplification/synaptique", [Lux Scène Nationale](https://lux-valence.com/) (2008).
- **Florian Iochem** — [musician and researcher](https://accra-recherche.unistra.fr/laccra/membres/doctorants/florian-iochem/); bringing neuromuse's [historical sources](legacy/) online owes a great deal to him (2026). Many thanks to him.

## Acknowledgments

Neuromuse project has received support from:

- 2008: [DICRéAM](https://www.culture.gouv.fr/Divers/Outils-de-financement-des-entreprises-culturelles/Cinema-et-audiovisuel/Dispositif-pour-la-Creation-Artistique-Multimedia-et-Numerique-DICReAM) Dispositif pour la création artistique multimédia et numérique, [CNC](https://www.cnc.fr)
- 2004-2008: [CIRM](https://www.cirm-manca.org), Centre National de Création Musicale, Nice
- 2006: [Fondation Sophia Antipolis](https://www.sophia-antipolis.fr/en/sophia-antipolis-foundation/),  [Inria](https://www.inria.fr/en), France Telecom R&D (now [Orange Research](https://www.orange.com/en/our-group/our-innovation-approach/research)), [Infineon Technologies](https://www.infineon.com), [EURECOM](https://www.eurecom.fr/en/), [SAP Research Sophia Antipolis](https://www.sap.com), co-producers of "Symphonie des machines" (Voisin & Meier, 2006).
- 1999-2003: [Ircam (1999-2004)](https://www.ircam.fr), Paris

## License

- **Code** (`src/`, `examples/`, `tests/`…): GPL-3.0-or-later (GNU GPL version 3, or at your option any later
  version). See [LICENSE](LICENSE).
- **Documentation** (`doc/`) and **images** (`img/`), unless otherwise stated:
  [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/) (Creative Commons
  Attribution-NonCommercial-ShareAlike 4.0 International). You may share and adapt them for non-commercial purposes,
  crediting Frédéric Voisin and distributing your adaptations under the same license. Figures reproduced from other
  works keep their own license, as stated in their captions.

---

**Curious about the history?** Start with [HISTORY.md](doc/HISTORY.md).  
**Want to understand the philosophy?** Read [PHILOSOPHY.md](doc/PHILOSOPHY.md).  
**Ready to code?** Jump to [INSTALLATION.md](doc/INSTALLATION.md) and [EXAMPLES.md](doc/EXAMPLES.md).
