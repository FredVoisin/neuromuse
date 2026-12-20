# Publications & References

## Academic Papers

### Core papers on neuromuse

1. **Lindborg, P. (2003).** "Frédéric Voisin, à la recherche d'une Neuromuse." [*Frédéric Voisin, in search of a Neuromuse*]  
   DEA de musique et musicologie du XXe siècle, Université Paris IV – Sorbonne.  
   — The Neuromuse project, from "Taire" to "L'Écarlate", with an interview.

2. **Voisin, F., Meier, R. (2004).** "Playing Integrated Music Knowledges with Artificial Neural Networks."  
   *Journées d'Informatique Musicale / Sound and Music Computing*  
   IRCAM/Centre Pompidou, Paris, October 2004. [HAL-01612524](https://hal.science/hal-01612524v1)  
   — Presents *jit.robosom*, a self-organizing map for Max/MSP and Jitter written at CIRM, and shows how small maps, steered in real time by their temperature and learning sensitivity, go from classifying sounds to generating variations on short musical patterns.

3. **Voisin, F., Meier, R. (2009).** "On Analytical vs. Schizophrenic Procedures for Computing Music."  
   *Contemporary Music Review*, 28(2), pp. 205–219.  
   [DOI: 10.1080/07494460903322489](https://doi.org/10.1080/07494460903322489)  
   — Philosophical and technical analysis of different approaches to music computation, neuromuse as case study.

4. **Voisin, F. (2015).** "De la brousse dans les synthés." [*From the bush in the synths*]  
   In *Gilles Deleuze : la pensée-musique* (P. Criton & J.-M. Chouvel, eds.), Centre de documentation de la musique contemporaine, pp. 231–240.  
   [HAL-01611947](https://hal.science/hal-01611947v1)  
   — Ethnomusicological perspective on neuromuse and Deleuze's philosophy of music.

---

## Related Work & Influence

### Key references cited in neuromuse design

- **Kohonen, T. (1982).** "Self-Organized Formation of Topologically Correct Feature Maps."  
  *Biological Cybernetics*, 43(1), 59–69.  
  — Foundation for SOM architecture.

- **Elman, J. L. (1990).** "Finding Structure in Time."  
  *Cognitive Science*, 14(2), 179–211.  
  — Foundational work on recurrent networks (rMLP follows this approach).

- **Wessel, D., Wright, M. (2002).** "Problems and Prospects for Intimate Musical Control of Computers."  
  *Computer Music Journal*, 26(3), 11–22.  
  — Philosophical influence on real-time, interactive neural control.

### Artistic collaborations published

- **Delormas, J. (2008).** "Entretien avec Frédéric Voisin."  
  *Revue de lux*, n° 2, Scène nationale de Valence, printemps 2008, pp. 6–8.  
  — Interview on ethnomusicology, computing and music, the first real-time neural network concerts (2001), and *amplification/synaptique*, the project with composer Jean-Luc Hervé (interviewed in the same issue, pp. 22–24).

---

## Broader Context: Neural Networks in Music

### Before deep learning (1990s–2010s)

- **Griffith, N. J., Todd, P. M. (eds., 1999).** *Musical Networks: Parallel Distributed Perception and Performance.*  
  MIT Press.  
  — Comprehensive survey of PDP approaches to music.

- **Cope, D. (1996).** *Experiments in Musical Intelligence.*  
  A-R Editions.  
  — Algorithmic composition without neural networks, contemporary context.

### Deep learning era (2010s–present)

- **Briot, J.-P., Hadjeres, G., Pachet, F.-D. (2020).** *Deep Learning Techniques for Music Generation.*  
  Computational Synthesis and Creative Systems, Springer.  
  [DOI: 10.1007/978-3-319-70163-9](https://doi.org/10.1007/978-3-319-70163-9); shorter version: "Deep Learning Techniques for Music Generation – A Survey", [arXiv:1709.01620](https://arxiv.org/abs/1709.01620) (2017, revised 2019).  
  — Survey of deep learning for generating music, by objective, representation, architecture, challenge and strategy.

---

## Ethnomusicological Context

Neuromuse emerges from Fred Voisin's training in ethnomusicology and fieldwork with Central African xylophone traditions:

- **Voisin, F. (1989–1995).** Extensive fieldwork with **Aka, Gbaya, and Manza** peoples (Central African Republic).  
  Focus: musical scales and xylophone tuning, studied interactively with the musicians using a programmed synthesizer (DX7).  
  — This background shaped neuromuse's philosophy: learning from implicit, embodied knowledge rather than explicit rules.

### Relevant ethnomusicological work

- **Arom, S. (1985).** *Polyphonies et polyrythmies instrumentales d'Afrique centrale : structure et méthodologie.*  
  SELAF, Paris. English translation: *African Polyphony and Polyrhythm: Musical Structure and Methodology*, Cambridge University Press, 1991.

- **Sachs, C. (1943).** *The Rise of Music in the Ancient World, East and West.*  
  W. W. Norton.

---

## Software & Systems Design

### Common Lisp resources

- **Graham, P. (1993).** *On Lisp: Advanced Techniques for Common Lisp.*  
  Prentice Hall.  
  — Covers CLOS (Common Lisp Object System), the framework neuromuse uses.

- **Seibel, P. (2005).** *Practical Common Lisp.*  
  Apress. (Free online: [gigamonkeys.com/book](https://gigamonkeys.com/book/))  
  — Practical guide to Lisp; neuromuse code follows these idioms.

### Neural Network Fundamentals

- **Rumelhart, D. E., Hinton, G. E., Williams, R. J. (1986).** "Learning Representations by Back-Propagating Errors."  
  *Nature*, 323, 533–536.  
  — Backpropagation algorithm, implemented in neuromuse MLP.

- **Haykin, S. (2009).** *Neural Networks and Learning Machines* (3rd ed.).  
  Prentice Hall.  
  — Comprehensive reference; neuromuse architectures map to chapters on MLPs and SOMs.

---

## How to Cite neuromuse

If you use neuromuse in research, cite it as:

```bibtex
@software{voisin2026neuromuse,
  author = {Voisin, Frédéric},
  title = {neuromuse: Artificial Neural Networks for Music and Artistic Production},
  year = {2026},
  publisher = {Zenodo},
  doi = {10.5281/zenodo.24768801},
  url = {https://github.com/FredVoisin/neuromuse},
  note = {Common Lisp library; ASDF system}
}
```

Or in plain text:

> Voisin, F. (2026). *neuromuse: Artificial neural networks for music and artistic production* [Software]. Zenodo. https://doi.org/10.5281/zenodo.24768801

This DOI always points to the latest version; to cite a specific version, use its own DOI, e.g. [10.5281/zenodo.24768802](https://doi.org/10.5281/zenodo.24768802) for v2026.12.

---

## Online Resources

- **IRCAM:** [http://www.ircam.fr](http://www.ircam.fr) — Original research home
- **CNMAT (UC Berkeley):** [http://cnmat.berkeley.edu](http://cnmat.berkeley.edu) — David Wessel & Adrian Freed's lab
- **Common Lisp:** [http://www.sbcl.org](http://www.sbcl.org), [http://gigamonkeys.com/](http://gigamonkeys.com/)
- **OpenMusic (IRCAM):** [http://openmusic-project.github.io/](http://openmusic-project.github.io/)

---

**Last updated:** December 2026
