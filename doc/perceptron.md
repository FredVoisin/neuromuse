# Le perceptron : règles de Rosenblatt et de Calcraft

*Décembre 2026. Code : `src/perceptron.lisp` ; exemple : `examples/perceptron-test.lisp` ; tests :
`tests/neuromuse.lisp` (sous-test « perceptron »).*

Le perceptron est le premier réseau de neuromuse : un programme écrit à l'IRCAM en mars 1999, dans OpenMusic, qui
apprenait à reconnaître des chiffres dessinés sur une rétine de 5 × 6 cellules (l'original est sous `legacy/`). C'est
un réseau **à une seule couche de synapses**, des entrées vers les sorties, sans couche cachée : chaque sortie
s'allume si la somme pondérée de ses entrées (son *champ*) dépasse 0.

Depuis décembre 2026, la classe `perceptron` offre **deux règles d'apprentissage**, choisies par la clé `regle`.

## Construire, apprendre, interroger

```lisp
(make-perceptron p 30 10)                                ; 30 entrées, 10 sorties, règle de Rosenblatt
(make-perceptron p 30 10 :bias t)                        ; avec un biais (un seuil appris)
(make-perceptron p 30 10 :bias t :regle :calcraft)       ; perceptron à marge, marge 10
(make-perceptron p 30 10 :bias t :regle :calcraft :marge 5)

(train-perceptron p stimuli buts)        ; époques jusqu'à ce que tout soit juste, ou (stop p) époques
(run-perceptron p :in stimulus)          ; -> la sortie, une liste de 0/1
(perceptron-activity p :in stimulus)     ; -> les champs, avant le seuil
```

Comme toutes les architectures de neuromuse, `learn` fait **un pas** sur `(input p)` et `(goal p)`, et rend le
réseau ; `train-perceptron` est la boucle d'époques. Les buts sont en 0/1, une valeur par sortie. Autres slots :
`learn-fact` (taux de Rosenblatt, 0,1), `out-fun` (`#'binary`, ou `#'boltzmann` pour le perceptron probabiliste
« B » de 1999, dont `noise` est la température de Boltzmann), `target-error`, `stop`.

## Les deux règles

### `:rosenblatt` (défaut, celle de 1999)

w_ij ← w_ij + l · (t_j − o_j) · x_i

La règle de Widrow-Hoff appliquée à la sortie à seuil o_j = 1 si h_j > 0, sinon 0. Comme o_j est binaire, (t_j − o_j)
vaut −1, 0 ou +1 : **seules les sorties fausses sont corrigées**. C'est la règle de Rosenblatt (1958). Si les
exemples sont linéairement séparables, elle converge (théorème du perceptron) ; mais elle s'arrête dès que chaque
exemple est classé juste, même de justesse.

### `:calcraft` (perceptron à marge)

si h_j · T_j < marge : w_ij ← w_ij + T_j · x_i / k, avec T_j = 2 t_j − 1 (le but en ±1)

D'après Calcraft, Adams & Davey (2009), dans la lignée du perceptron à marge (Gardner 1988 ; Krauth & Mézard 1987).
**Toute sortie dont le champ n'est pas du bon côté du seuil avec une marge suffisante est corrigée, même si elle est
déjà juste.** k est le nombre d'entrées (biais compris) : chaque correction déplace le champ d'environ 1, et la marge
(10 par défaut, la valeur des auteurs) se compte dans cette unité. `learn-fact` ne sert pas ; `current-error` compte
les sorties hors marge, si bien que `train-perceptron` continue jusqu'à ce que toutes les marges soient atteintes.

| | `:rosenblatt` | `:calcraft` |
|---|---|---|
| Quand corriger | sortie fausse (o ≠ t) | champ sans marge suffisante (h·T < marge), même si la sortie est juste |
| Codage du but | 0/1 | ±1 (converti) |
| Pas | l · (t − o) · x, l = `learn-fact` | T · x / k, normalisé par le nombre d'entrées |
| Fin de l'apprentissage | tout est juste | tout est juste **avec de la marge** |
| Apprentissage | rapide | plus long (souvent 10 fois plus d'époques) |
| Robustesse au bruit | faible | forte |

Les entrées sont prises telles qu'on les donne : en 0/1, une entrée nulle n'apprend pas (avec les deux règles) ; en
±1, comme chez Calcraft et al., toutes apprennent.

## Pourquoi la marge compte : mesures

**Les chiffres de 1999** (`examples/perceptron-test.lisp` : les 10 chiffres sur la rétine de 5 × 6, une sortie par
chiffre, biais) — les deux règles apprennent les 10 chiffres exactement (Rosenblatt en 123 époques, Calcraft en
1 072) ; on inverse ensuite quelques cellules au hasard, 100 tirages par chiffre :

| Cellules inversées (sur 30) | Rosenblatt : sortie exacte | Rosenblatt : bon chiffre le plus actif | Calcraft : sortie exacte | Calcraft : bon chiffre le plus actif |
|---|---|---|---|---|
| 1 | 0,15 | 0,46 | **0,96** | **0,98** |
| 2 | 0,07 | 0,37 | **0,88** | **0,95** |
| 3 | 0,08 | 0,32 | **0,77** | **0,89** |
| 4 | 0,05 | 0,27 | **0,67** | **0,83** |

**Des motifs aléatoires** (40 entrées, 4 sorties, biais ; réponses exactes sur des motifs bruités) :

| Motifs, codage des entrées | Bruit | Rosenblatt | Calcraft |
|---|---|---|---|
| 10, en 0/1 | 5 % | 0,690 | **0,998** |
| 10, en 0/1 | 10 % | 0,508 | **0,938** |
| 10, en 0/1 | 20 % | 0,288 | **0,752** |
| 20, en 0/1 | 10 % | 0,508 | **0,783** |
| 10, en ±1 | 10 % | 0,448 | **0,932** |

La règle de Rosenblatt place la frontière de décision au plus près des exemples : la moindre déformation les fait
passer de l'autre côté. La marge l'écarte des exemples, ce qui revient à mémoriser chaque exemple avec une **zone de
tolérance** autour de lui.

## Lien avec Hopfield

La même règle sert, dans un réseau de Hopfield, à apprendre chaque cellule à partir des autres : c'est
`hopfield-creux` (voir [memoires-associatives.md](memoires-associatives.md)). Le perceptron est hétéro-associatif (des
entrées vers des sorties distinctes, un seul passage) ; `hopfield-creux` est auto-associatif (chaque cellule apprend
son propre état, le rappel est itéré jusqu'à un point fixe), sans biais, avec un masque de connexions. Les deux
gardent donc chacun leur boucle d'apprentissage.

## Limite connue

Sans couche cachée, un perceptron ne sait séparer les exemples que par des hyperplans : le OU exclusif reste hors de
portée, quelle que soit la règle (Minsky & Papert 1969). Il faut alors un MLP (`examples/mlp-test.lisp`).

## Références

- Calcraft, L., Adams, R. & Davey, N. (2009). The Performance of Sparsely-Connected 2D Associative Memory Models with
  Non-Random Images. In J. Mayor, N. Ruh & K. Plunkett (éd.), *Connectionist Models of Behaviour and Cognition II*
  (p. 103-114). World Scientific.
- Gardner, E. (1988). The space of interactions in neural network models. *Journal of Physics A*, 21, 257-270.
- Krauth, W. & Mézard, M. (1987). Learning algorithms with optimal stability in neural networks. *Journal of Physics
  A*, 20, L745-L752.
- Minsky, M. & Papert, S. (1969). *Perceptrons*. MIT Press.
- Rosenblatt, F. (1958). The perceptron: a probabilistic model for information storage and organization in the
  brain. *Psychological Review*, 65, 386-408.
