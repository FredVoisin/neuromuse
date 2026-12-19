# Mémoires associatives : `auto-assoc`, Hopfield et leurs variantes

*Décembre 2026. Code : `src/hopfield.lisp`, `src/auto-assoc.lisp` ; tests : `tests/neuromuse.lisp`.*

neuromuse a deux mémoires auto-associatives depuis 2001, portées de `legacy/neuromuse-2001-concert/"ANN 1.4.lisp"` :
`hopfield` et `auto-assoc`. En décembre 2026, cinq variantes de Hopfield leur ont été ajoutées, et les deux familles
ont reçu un parent commun, `memoire-associative`. Ce document décrit la famille, ce qui a changé, et pourquoi.

## La famille

```
memoire-associative                    (ann)  in-size, net N x N, learning-rule
|-- auto-assoc             un passage, règle delta, diagonale apprise (2001)
`-- hopfield               Hebb, rappel à seuil (2001)
    |-- hopfield-creux         règle du perceptron, connexions « petit monde »
    |   `-- hopfield-sequence  Hebb asymétrique : chaque motif appelle le suivant
    |-- hopfield-moderne       mémoire dense : le rappel est une attention
    |-- hopfield-boltzmann     rappel stochastique à température
    `-- hopfield-continu       sorties 0..1, motifs appris comme points fixes
```

Toutes se construisent par `make-hopfield` (ou `make-auto-assoc`), apprennent un pas par `learn` (qui rend
l'instance, comme toutes les architectures de neuromuse), répètent l'apprentissage par `learn-motifs`, et se
dessinent par `write-dot`. Les Hopfield ont en plus `run-hopfield` (un pas de rappel), `rappeler` (jusqu'à un
point fixe) et `energie`.

| Classe | D'après | Apprentissage | Rappel | Mesuré (motifs aléatoires) |
|---|---|---|---|---|
| `auto-assoc` | neuromuse 2001 | règle delta (`learning-rule`, Widrow-Hoff), diagonale comprise | un passage, `tanh` | filtre de nouveauté (*L'Écarlate*, 2001) |
| `hopfield` | Hopfield 1982 | Hebb | seuil, synchrone | capacité ~0,138 N |
| `hopfield-creux` | Calcraft, Adams & Davey 2009 | règle du perceptron (seuil T = 10), `connexions` en petit monde | seuil sur ±1 | 100 cellules : 40 motifs stables, 38 corrigés (Hebb : aucun dès 20) |
| `hopfield-sequence` | Sompolinsky & Kanter 1986 ; STDP en taux | w_ji += ξ_i(t) ξ_j(t−1) / k | un pas = le motif suivant (`rejouer`) | suite de 8 motifs rejouée en boucle |
| `hopfield-moderne` | Krotov & Hopfield 2016 ; Ramsauer et al. 2021 | les motifs sont gardés tels quels | ξ ← signe(Xᵀ softmax(β X ξ)) : une attention | 100 cellules : 300 motifs sur 300 retrouvés depuis 20 % de bruit |
| `hopfield-boltzmann` | Hinton & Sejnowski 1985 ; Glauber | Hebb (hérité) | asynchrone, p(+1) = 1/(1+e^(−2h/T)), T = `noise` | écart au motif : 0 (T = 0), 11 (T = 0,6), 40 (T = 1) cellules sur 100 |
| `hopfield-continu` | Hopfield 1984 | règle delta : chaque motif devient un point fixe | dynamique v += pas·(−v + g(Wv + b)) | 30 cellules, 3 motifs : bruit 0,12 → 0,004 ; tiers masqué complété |

## `auto-assoc` et Hopfield : ce qu'est exactement `auto-assoc`

`auto-assoc` (2001) est un **associateur linéaire à une couche appris par la règle delta** : chaque cellule apprend
à reproduire sa propre entrée à partir de toutes les entrées (Widrow-Hoff, sortie `logistic`), et le rappel est **un
seul passage**, sortie_i = tanh(Σ_j w_ij x_j). En concert, en 2001, on mesurait la distance entre l'entrée et sa
reconstruction : petite pour un mouvement proche des situations apprises, grande pour un mouvement nouveau, au sens
du *filtre de nouveauté* de Kohonen (voir [auto-assoc-exemples.md](auto-assoc-exemples.md)).

C'est, à peu près, **un pas de rappel de `hopfield-continu`** : même règle delta, même slot `learning-rule`, même
signature `(w ti oi xj l)`. Trois différences les séparent :

1. **pas de dynamique** : `auto-assoc` ne fait qu'un passage, Hopfield itère jusqu'à un attracteur ;
2. **la diagonale est apprise** dans `auto-assoc` : w_ii = 1 suffirait à reproduire l'entrée sans rien associer
   (Hopfield garde la diagonale nulle). Un `auto-assoc` de 5 cellules, essayé comme garde-fou sur des trames de 5
   gestes musculaires, reconstruisait mal (écart moyen 0,22) : il y a trop peu de cellules pour que l'association
   l'emporte ;
3. **`logistic` à l'apprentissage, `tanh` au rappel**, deux sigmoïdes d'échelles différentes (0..1 et −1..1).

## La discussion : comment relier les deux familles

| Option | Ce qu'elle fait | Retenue ? |
|---|---|---|
| A. Ne rien changer, documenter | deux codes parallèles, identiques sur plusieurs points | non |
| **B. Un parent commun `memoire-associative`** | `auto-assoc` et `hopfield` en héritent ce qu'ils ont en commun | **oui** |
| C. Faire d'`auto-assoc` le parent de tous les Hopfield | « auto-associatif » est bien le nom général de la famille, mais il faudrait renommer l'`auto-assoc` actuel et en faire une classe abstraite : cela casserait `gp-rules`, la fenêtre GUI, les exemples, la documentation et les sauvegardes | non |
| D. Faire d'`auto-assoc` une sous-classe de `hopfield-continu` | « un Hopfield continu à un pas, avec diagonale » | non : l'initialisation et le rappel d'`auto-assoc` changeraient, donc aussi les résultats de 2001 |

**Option B, ce qui a été fait :**

- `memoire-associative` (sous-classe d'`ann`), définie **en tête de `src/hopfield.lisp`** (chargé avant
  `src/auto-assoc.lisp` : pas de changement de `neuromuse.asd`), porte les slots `in-size`, `net`, `previous` et
  `learning-rule`, et les méthodes jusque-là écrites deux fois :
  - `print-object` (le nom réel de la classe), `check-shape` (pas de but séparé), `edges` (un arc par paire) ;
  - `learn-motifs` (répéter `learn` sur une liste de motifs, jusqu'à ce que le réseau ne change plus) ;
  - `write-dot` (`src/read-write.lisp`) : une seule méthode au lieu de deux ;
  - la fenêtre de la GUI d'`auto-assoc` (`src/gui.lisp`, section 9) s'ouvre désormais pour **toute** mémoire
    associative : `(neuromuse-gui:gui un-hopfield)` montre la grille des cellules (`output`) et la courbe de la
    distance entre l'entrée et le rappel. Une fonction `activite-cellule` ramène chaque sortie à 0..1 selon la
    classe (−1..1 pour `auto-assoc`, 0/1 ou 0..1 pour les Hopfield).
- `learning-rule` monte dans le parent : `auto-assoc` et `hopfield-continu` la partagent (une règle évoluée par la
  GP s'applique aux deux) ; Hebb et les autres variantes ne s'en servent pas.
- **Rien n'est renommé et aucun comportement ne change** : `auto-assoc`, `hopfield`, `run-auto-assoc`,
  `run-hopfield`, `make-hopfield` et `make-auto-assoc` gardent leurs noms et leurs résultats ; les tests existants
  passent tels quels (18 groupes), comme ceux de la GP (11, dont les règles évoluées pour `auto-assoc`).
- `make-hopfield` accepte `:class` et d'autres paramètres pour construire une sous-classe :
  `(make-hopfield hm 64 :class 'hopfield-moderne :beta 1.0)`.

## Entraîner un Hopfield continu

Le Hopfield continu (Hopfield 1984) a des neurones à sortie graduée v_i = g(u_i) et une dynamique en temps continu,
τ du_i/dt = −u_i + Σ_j w_ij v_j + I_i. Avec des poids symétriques, une énergie décroît et l'état se stabilise. Trois
façons de l'entraîner :

1. **Hebb**, comme le binaire, seul le rappel changeant (intégration de la dynamique) : simple, mais la capacité est
   celle de Hebb, et des motifs à valeurs graduées sont mal reproduits ;
2. **la règle delta, pour que chaque motif soit un point fixe** (ξ = g(Wξ + b)) : Widrow-Hoff appliqué à chaque
   neurone, le motif étant à la fois entrée et cible. **C'est la voie de `hopfield-continu`**, la contrepartie
   continue de la règle du perceptron de `hopfield-creux`, et la règle d'`auto-assoc` ;
3. **la rétropropagation récurrente** (Pineda 1987, Almeida 1987), qui apprend les bassins d'attraction eux-mêmes :
   la plus puissante, la plus lourde (deux relaxations par exemple).

**Un constat mesuré sur la symétrie** (30 cellules, 6 motifs, 3 000 passes) : si W est symétrisée après chaque pas
(ce qui garantit la convergence), les motifs ne sont plus que des points fixes approchés (écart 0,002) et
**instables** — la dynamique partie du motif s'en éloigne (0,077) ; sans symétrie, ce sont des points fixes exacts et
attracteurs (bruit 0,119 → 0,073). D'où `symetrique` à `nil` par défaut ; la convergence n'est alors plus garantie en
théorie (`iterations` borne le rappel), mais elle a été observée dans tous les essais.

**La capacité est faible** : à 3 motifs pour 30 cellules, le bruit est presque entièrement effacé (0,12 → 0,004) ;
à 6 motifs pour 30, les bassins d'attraction ont disparu (le rappel n'améliore plus rien). C'est le prix des valeurs
continues. Pour des trames de gestes musculaires (5 valeurs), il faudrait mémoriser des fenêtres de plusieurs trames
plutôt que des trames isolées.

## Références

- Calcraft, L., Adams, R. & Davey, N. (2009). The Performance of Sparsely-Connected 2D Associative Memory Models with
  Non-Random Images. In J. Mayor, N. Ruh & K. Plunkett (éd.), *Connectionist Models of Behaviour and Cognition II*
  (p. 103-114). World Scientific.
- Hinton, G. E. & Sejnowski, T. J. (1985). A learning algorithm for Boltzmann machines. *Cognitive Science*, 9,
  147-169.
- Hopfield, J. J. (1982). Neural networks and physical systems with emergent collective computational abilities.
  *PNAS*, 79, 2554-2558.
- Hopfield, J. J. (1984). Neurons with graded response have collective computational properties like those of
  two-state neurons. *PNAS*, 81, 3088-3092.
- Krotov, D. & Hopfield, J. J. (2016). Dense Associative Memory for Pattern Recognition. *NeurIPS*.
- Ramsauer, H. et al. (2021). Hopfield Networks is All You Need. *ICLR*.
- Sompolinsky, H. & Kanter, I. (1986). Temporal Association in Asymmetric Neural Networks. *Physical Review
  Letters*, 57, 2861-2864.
