# neuromuse documentation

**Frédéric Voisin** · [![ORCID](https://img.shields.io/badge/ORCID-0000--0002--7879--5304-A6CE39?logo=orcid&logoColor=white)](https://orcid.org/0000-0002-7879-5304)

Dates are those of the git history: *online since* is the first commit of the document, *last update* its latest change.

## Start here

| Document | What it is | Lang. | Online since | Last update |
|---|---|---|---|---|
| [PHILOSOPHY.md](PHILOSOPHY.md) | Why neuromuse exists: the mindset behind the library | EN | 2026-09-27 | 2026-11-25 |
| [PHILOSOPHY.fr.md](PHILOSOPHY.fr.md) | *Philosophie du projet neuromuse* (French version) | FR | 2026-10-01 | 2026-11-25 |
| [HISTORY.md](HISTORY.md) | 25 years of neuromuse: from IRCAM (1999) to today, pieces and collaborators | EN | 2026-09-27 | 2026-11-25 |
| [INSTALLATION.md](INSTALLATION.md) | Installation and setup (SBCL, ASDF, Quicklisp) | EN | 2026-09-27 | 2026-10-08 |
| [EXAMPLES.md](EXAMPLES.md) | The general training workflow and tips, with links to the walkthrough for each architecture | EN | 2026-09-27 | 2026-10-11 |
| [GALLERY.md](GALLERY.md) | Visual history: images of networks, pieces and performances | EN | 2026-09-27 | 2026-11-25 |
| [PUBLICATIONS.md](PUBLICATIONS.md) | Publications and references | EN | 2026-09-27 | 2026-11-25 |

## Networks, step by step

| Document | What it is | Lang. | Online since | Last update |
|---|---|---|---|---|
| [perceptron.md](perceptron.md) | *Le perceptron* : the 1999 single-layer network, Rosenblatt's rule and the margin rule of Calcraft et al. (`:regle :calcraft`), with noise-robustness measures | FR | 2026-12-04 | 2026-12-04 |
| [fperceptron-max-2003.md](fperceptron-max-2003.md) | *fperceptron* : the perceptron in Max (2002–2003), three abstractions and a patch that learns ten digits on a 4 × 5 retina, with the screenshot of the patch | FR | 2026-12-22 | 2026-12-22 |
| [MLP-exemples.md](MLP-exemples.md) | Training multi-layer perceptrons, and the recurrent MLP of *L'Écarlate* (2001) replayed | EN | 2026-09-27 | 2026-12-12 |
| [rmlp-elman-vs-jordan.md](rmlp-elman-vs-jordan.md) | Elman, Jordan or both in `rmlp`: how to tell them apart, and what each remembers (delayed copy, cycle replay) | EN | 2026-07-20 | 2026-12-12 |
| [mlp-recurrents.md](mlp-recurrents.md) | *Les réseaux de neuromuse et les MLP récurrents* : the up-to-date inventory of every network class, how the Elman `rmlp` works step by step, and its Jordan and Elman + Jordan variants (context decay, teacher forcing), and why they are variants of `rmlp` rather than a single MLP class | FR | 2026-12-12 | 2026-12-16 |
| [esn.md](esn.md) | *Le réseau à états d'écho* : the `esn` class (Jaeger 2001-2002), a fixed random reservoir of which only the readout is learnt, by ridge regression, without backpropagation through time; usage and a measured example (two superimposed sine waves) | FR | 2026-12-17 | 2026-12-17 |
| [SOM-exemples.md](SOM-exemples.md) | Self-organizing maps | EN | 2026-09-30 | 2026-10-05 |
| [som-distances.md](som-distances.md) | SOM distances, neighbourhood and grid topologies: the October 2026 changes | FR | 2026-10-05 | 2026-10-20 |
| [auto-assoc-exemples.md](auto-assoc-exemples.md) | Auto-associative memory, and its use on stage in 2001 (*L'Écarlate*) | EN | 2026-10-01 | 2026-10-01 |
| [rosom-et-rsom.md](rosom-et-rsom.md) | *Cartes auto-organisatrices récurrentes* : the three `rosom` models (`:cirm-2004`, `:kaipainen-2003`, `:kaipainen-1997`) and the `rsom`, what changes from one to the other, the December 2026 fixes, measurements, and what remains to do | FR | 2026-12-12 | 2026-12-17 |
| [memoires-associatives.md](memoires-associatives.md) | *Mémoires associatives* : `auto-assoc`, Hopfield and five new variants (sparse, sequence, modern, Boltzmann, continuous), their common parent class, and how a continuous Hopfield is trained | FR | 2026-12-04 | 2026-12-04 |

## Input, output, real time

| Document | What it is | Lang. | Online since | Last update |
|---|---|---|---|---|
| [dynamique-information.md](dynamique-information.md) | *Dynamique de l'information* : surprise, uncertainty and predictive information of a sequence or of a playing network, after Abdallah & Plumbley (2009) | FR | 2026-12-04 | 2026-12-16 |
| [info-etat.md](info-etat.md) | *Mesurer l'état d'un réseau à chaque pas* : the `info` slots of every network (binary entropy, spread, activity and saturation of each layer, recorded at each `run` and `learn`), for the agent that embeds it | FR | 2026-12-16 |2026-12-17 |
| [temperature.md](temperature.md) | *Température et bruit*: the two words in the literature and in neuromuse, `temperature` (on the connections) and `noise` (on the outputs), what each network class does with them, which classes keep the draws in the learnt weights; `noiser`, which sets on any network or agent the settings it reads (REPL or OSC), and `noiser-fct`, a programme recomputed at each step (annealing, noise following the error...); coming from v2026.12.2 (`net-temp`, `temp`) and converting saved networks | FR | 2026-12-17 | 2026-12-19 |
| [formats.md](formats.md) | Saving, tracing and visualizing a network (files, Graphviz) | EN | 2026-10-11 | 2026-10-11 |
| [opensoundcontrol.md](opensoundcontrol.md) | Open Sound Control: networks talking to Pd, Max or SuperCollider | EN | 2026-10-20 | 2026-12-17 |
| [liberer-ports-udp.md](liberer-ports-udp.md) | *Libérer les ports UDP encore ouverts par SBCL*: in case of need, freeing ports held by a Lisp image | FR | 2026-12-04 | 2026-12-04 |

## Notes

| Document | What it is | Lang. | Online since | Last update |
|---|---|---|---|---|
| [memo-cuda-gtx950m-debian12.md](memo-cuda-gtx950m-debian12.md) | *Mémo* on configuring CUDA on a GTX 950M (Debian 12), and why the GPU does not help neuromuse | FR | 2026-07-20 | 2026-07-20 |
| [documentation.txt](documentation.txt) | Early working notes listing the classes and their slots | EN | 2026-07-19 | 2026-07-19 |

## License

The documentation and images are under [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/) unless
otherwise stated; the code is under GPL-3.0-or-later. See the [main README](../README.md#license).
