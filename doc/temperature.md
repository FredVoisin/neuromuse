# Température et bruit : `temperature` et `noise`

*Décembre 2026. Code : `temperature`, `noise`, `remplacer-au-hasard` (`src/maths.lisp`, `src/neuromuse-main.lisp`) et
les méthodes de chaque classe ; `noiser` (`src/bruit.lisp`). Tests : `tests/neuromuse.lisp`.*

En bref, dans neuromuse :

- **la température agit sur les connexions** : `(setf (temperature r) 0.05)` ;
- **le bruit agit sur la sortie des cellules** : `(setf (noise r) 0.1)`.

Les deux valent 0 par défaut. Jusqu'à la version v2026.12.2, ils s'appelaient `net-temp` et `temp` : voir
[Venir de v2026.12.2 ou d'avant](#venir-de-v2026122-ou-davant).

## Température, bruit et hasard

### L'usage scientifique

**Le hasard** est ce qui est tiré. Dans un programme il est pseudo-aléatoire : la même graine (`*random-state*`) donne
la même suite de tirages. Les poids initiaux, l'ordre des exemples, le bruit et la température y puisent tous.

**Le bruit** est une perturbation au hasard ajoutée à une valeur. On le nomme d'après l'endroit où on l'ajoute :

- sur les entrées ; avec un bruit faible, l'apprentissage équivaut à une régularisation (Bishop 1995) ;
- sur les poids, *weight noise* ou bruit synaptique ; pendant l'apprentissage d'un MLP, il améliore la tolérance aux
  pannes et la généralisation (Murray & Edwards 1994 ; Graves 2011) ;
- sur les activations, *activation noise* ; le *dropout*, qui éteint des cellules au hasard, en est un cas (Srivastava
  et al. 2014).

**La température** est un paramètre emprunté à la physique statistique. Elle n'est pas une perturbation : elle règle
la part du hasard dans un choix. À température nulle, le choix est déterminé ; plus elle monte, plus les issues
deviennent équiprobables. On la trouve à trois endroits :

- **l'état des cellules.** Dans la machine de Boltzmann (Ackley, Hinton & Sejnowski 1985), une cellule s'allume avec la
  probabilité 1/(1 + e^(−x/T)). Baisser T peu à peu est le recuit simulé (Kirkpatrick, Gelatt & Vecchi 1983). Pour le
  réseau de Hopfield, la même température se lit aussi comme un bruit synaptique (Amit, Gutfreund & Sompolinsky 1987) ;
- **la sortie *softmax*.** Les scores sont divisés par T avant d'être changés en probabilités (Hinton, Vinyals & Dean
  2015) ;
- **l'apprentissage.** Les poids eux-mêmes sont agités, et T dit à quel point (Seung, Sompolinsky & Tishby 1992 ;
  Welling & Teh 2011, qui ajoutent un bruit à chaque pas de gradient).

Les deux mots se recoupent donc : un bruit dont on règle l'amplitude joue souvent le rôle d'une température.

### L'usage populaire

Depuis les modèles de langage, « la température » est le réglage de « créativité » : c'est le T du *softmax*, donc un
réglage de la **sortie**. « Le bruit » désigne tantôt un parasite, ce qui gêne dans des données, tantôt la matière de
départ des modèles de diffusion, qui forment une image en retirant peu à peu du bruit.

En une phrase : **le hasard est le tirage, le bruit est ce qu'on ajoute, la température règle combien.**

### Le choix de neuromuse

La littérature distingue les deux mots par leur nature. neuromuse les distingue par **l'endroit où le hasard agit** :

| | Agit sur | Réglage | Image |
|---|---|---|---|
| **température** | les connexions | `temperature` | le réseau est agité de l'intérieur : il calcule avec des poids qui tremblent |
| **bruit** | la sortie des cellules | `noise` | le réseau calcule juste, sa réponse est brouillée |

C'est une convention propre à neuromuse. Trois écarts avec l'usage courant sont à retenir :

- notre `temperature` est ce que la littérature appelle le plus souvent *weight noise* ;
- la température d'un modèle de langage agit sur la sortie : ici, elle serait du côté de `noise` ;
- pour `hopfield-boltzmann` et le perceptron à fonction `boltzmann`, c'est **`noise`** qui est la température T de
  Boltzmann, puisqu'elle agit sur l'état des cellules.

### Références

- D. H. Ackley, G. E. Hinton, T. J. Sejnowski, « A learning algorithm for Boltzmann machines », *Cognitive Science* 9,
  1985 ([pdf](https://papers.cnl.salk.edu/PDFs/A%20learning%20algorithm%20for%20Boltzmann%20machines%201985-4616.pdf)).
- D. J. Amit, H. Gutfreund, H. Sompolinsky, « Statistical mechanics of neural networks near saturation », *Annals of
  Physics* 173, 1987.
- C. M. Bishop, « Training with noise is equivalent to Tikhonov regularization », *Neural Computation* 7(1), 1995
  ([pdf](https://pages.cs.wisc.edu/~yliang/cs760_fall18/Bishop_Noise.pdf)).
- A. Graves, « Practical variational inference for neural networks », NIPS 2011
  ([page](https://proceedings.neurips.cc/paper/2011/hash/7eb3c8be3d411e8ebfab08eba5f49632-Abstract.html)).
- G. Hinton, O. Vinyals, J. Dean, « Distilling the knowledge in a neural network », 2015
  ([arXiv](https://arxiv.org/abs/1503.02531v1)).
- S. Kirkpatrick, C. D. Gelatt, M. P. Vecchi, « Optimization by simulated annealing », *Science* 220, 1983.
- A. F. Murray, P. J. Edwards, « Enhanced MLP performance and fault tolerance resulting from synaptic weight noise
  during training », *IEEE Transactions on Neural Networks* 5(5), 1994
  ([notice](https://scilit.com/publications/17232674196120215ba860f3dab44273)).
- H. S. Seung, H. Sompolinsky, N. Tishby, « Statistical mechanics of learning from examples », *Physical Review A* 45,
  1992 ([notice](https://cris.huji.ac.il/en/publications/statistical-mechanics-of-learning-from-examples/)).
- N. Srivastava, G. Hinton, A. Krizhevsky, I. Sutskever, R. Salakhutdinov, « Dropout: a simple way to prevent neural
  networks from overfitting », *Journal of Machine Learning Research* 15, 2014.
- M. Welling, Y. W. Teh, « Bayesian learning via stochastic gradient Langevin dynamics », ICML 2011
  ([pdf](https://icml.cc/imls/conferences/2011/papers/398_icmlpaper.pdf)).

## Lire, régler, tirer

`temperature` et `noise` ont deux usages, selon le nombre d'arguments :

| Forme | Effet |
|---|---|
| `(temperature r)`, `(noise r)` | le réglage d'un réseau, d'un neurone ou d'un agent |
| `(setf (temperature r) 0.05)`, `(setf (noise r) 0.1)` | le change ; par OSC, `/neuromuse/control temperature 0.05` |
| `(temperature r p)` | une copie des connexions de `r`, agitées entre −p et +p ; celles de `r` ne changent pas |
| `(noise x p)` | la valeur `x` (nombre, liste, tableau), chaque nombre déplacé au hasard entre −p et +p |

`(noise r p)`, sur un réseau, est une erreur : agiter les connexions est le rôle de `temperature`. Un agent n'a pas de
connexions à lui : `(temperature agent p)` est aussi une erreur. À la construction, les réglages se donnent par
`:temperature` et `:noise`. Un `agent` propage les deux aux réseaux qu'il contient (`src/agent.lisp`). Dans les
fonctions de transfert (`logistic`, `boltzmann`...), la clé est `:noise`, puisqu'elle agit sur la sortie.

Quelques classes ont d'autres réglages : le `rosom` (`noise-som`, `noise-rosom`) et le `rmlp` (`bruit-forcage`).
`noiser` les règle tous de la même façon, chaque réseau prenant ceux qu'il lit (voir plus bas).

## Les poids appris changent-ils ?

**Pendant le jeu, non.** `run-mlp`, `find-winner`, `run-esn`… tirent une copie agitée des poids, qui ne sert que pour
ce pas. Les poids du réseau sont intacts, et remettre `temperature` à 0 rend le réseau d'avant.

**Pendant `learn`, cela dépend de la classe :**

| Classe | Les tirages restent-ils dans les poids ? |
|---|---|
| `mlp`, `rmlp`, `transformer`, `lenet` | **oui** : les nouveaux poids sont les poids agités (entre −`learn-fact` × p et +`learn-fact` × p) plus la correction. Les tirages s'accumulent de pas en pas, comme une marche au hasard que l'apprentissage corrige |
| `rosom` `:kaipainen-1997` | **oui** : c'est le bruit N de l'éq. 9 de l'article, ajouté aux poids à chaque pas |
| `perceptron`, `neocognitron` | non : la correction est calculée avec les poids agités, mais ajoutée aux poids gardés |
| `som`, `rsom` | non : le tirage sert aux distances, donc au choix du gagnant et à la correction |
| `esn` | `W_in` et `W` ne changent jamais ; les tirages passent dans les états, dont `W_out` est calculé |
| Hopfield, `auto-assoc` | non : `learn` ne tire rien, seul le rappel est agité |

Pour le `mlp`, c'est voulu : c'est ce qui le sort des minima locaux (XOR, voir [MLP-exemples.md](MLP-exemples.md)).
Mais un réseau qui continue d'apprendre avec une température non nulle dérive, même sans erreur à corriger.

## Ce que fait chaque classe

| Classe | `temperature` (connexions) | `noise` (sorties) |
|---|---|---|
| `mlp`, `rmlp`, `transformer`, `lenet` | chaque poids reçoit un tirage uniforme entre −p et +p ; pendant `learn`, entre −(`learn-fact` × p) et +(`learn-fact` × p) | chaque sortie (la couche de sortie seulement) est remplacée, avec la probabilité p, par une valeur au hasard entre 0 et 1 ; avec une autre fonction de sortie, selon la loi de cette fonction |
| `neocognitron` | idem | chaque réponse de plan est remplacée, avec la probabilité p, par une valeur au hasard entre 0 et 1 |
| `perceptron` | chaque poids reçoit un tirage entre −p et +p, aussi pendant l'apprentissage | passé à `out-fun` : ignoré par `binary` (le défaut), température de Boltzmann avec `boltzmann` |
| `som` | chaque terme entrée × poids, et chaque poids comparé à l'entrée, reçoit un tirage entre −p et +p | — |
| `rsom` | chaque poids reçoit un tirage entre −p et +p dans le calcul des écarts intégrés | — |
| `rosom` | sur `activation` (ce que lisent les serveurs), comme la `som` ; pour `:kaipainen-1997`, aussi sur les poids à chaque `learn` | `noise-som` et `noise-rosom`, sur les distances des deux cartes, donc sur le choix du gagnant : tirage entre −p/2 et +p/2 (modèles `:cirm-2004` et `:kaipainen-2003`) |
| `hopfield`, `hopfield-creux`, `hopfield-sequence` | chaque connexion existante (poids non nul) reçoit un tirage entre −p et +p, à chaque pas du rappel | chaque cellule est tirée à pile ou face avec la probabilité p |
| `hopfield-moderne` | les motifs gardés, qui sont les poids de sa couche d'attention, reçoivent un tirage entre −p et +p | idem |
| `hopfield-boltzmann` | comme `hopfield` | la température de Boltzmann du rappel de Glauber ; `(echantillonner h depart n :bruits '(2 1 .5))` la fait décroître (recuit) |
| `hopfield-continu` | comme `hopfield`, tiré une fois pour toute la relaxation | chaque cellule de l'état final est remplacée, avec la probabilité p, par une valeur au hasard entre 0 et 1 |
| `auto-assoc` | comme `hopfield` | chaque cellule est remplacée, avec la probabilité p, par une valeur au hasard entre −1 et 1 (le domaine de `tanh`) |
| `esn` | chaque poids de `W_in`, chaque connexion existante de `W` et chaque poids de `W_out` reçoivent un tirage entre −p et +p, à chaque pas de `run-esn` et de `learn` | chaque sortie reçoit un bruit gaussien d'écart type p (la lecture est linéaire, sans domaine borné) |

`noise` a donc une loi par famille : remplacement au hasard pour les sorties bornées, Boltzmann pour
`hopfield-boltzmann` et le perceptron probabiliste, bruit gaussien additif pour la sortie linéaire de l'`esn`.

## Deux règles

**La température ne crée pas de connexion.** Dans les Hopfield et l'`esn`, seules les connexions existantes sont
agitées. Un `hopfield-creux` reste creux, et la diagonale d'un Hopfield reste nulle. Le réservoir de l'`esn`, qui n'a
que 10 % de connexions, ne devient pas dense : il serait sinon dix fois plus lent, et ce ne serait plus le même
réservoir.

**À zéro, rien n'est tiré.** Avec `temperature` et `noise` à 0, la suite des nombres au hasard n'avance pas : le calcul
est exactement celui d'un réseau sans hasard.

## Régler n'importe quel réseau : `noiser`

*Code : `src/bruit.lisp`.*

`(noise-settings r)` dit quels réglages de hasard le réseau `r` lit, en mots-clés :

| Classe | `noise-settings` |
|---|---|
| la plupart (`mlp`, `transformer`, `lenet`, `neocognitron`, Hopfield, `auto-assoc`, `esn`) | `:temperature :noise` |
| `perceptron` | `:temperature`, plus `:noise` si `out-fun` n'est pas `binary` |
| `rmlp` | `:temperature :noise :bruit-forcage` (ce dernier n'agit qu'avec `forcage`) |
| `som`, `rsom` | `:temperature` |
| `rosom` | `:temperature :noise-som :noise-rosom`, ou `:temperature` seule pour le modèle `:kaipainen-1997` |
| `agent` | `:temperature :noise`, qu'il propage, et ceux de tous ses réseaux |

`(noiser r :temperature 0.05 :noise-som 0.1 ...)` règle sur `r` ceux de ces réglages qu'il lit, et ignore les autres
avec un avertissement. Il rend `r`, et en second la liste des réglages ignorés. Les clés peuvent être des chaînes : en
OSC, `/neuromuse/control noiser temperature 0.05 noise-som 0.1` ; la casse et les accents sont ignorés. La requête
`/neuromuse/control état noise-settings` répond la liste des réglages lus.

Une valeur peut être une fonction de la valeur actuelle : `(noiser r :noise (lambda (x) (* x 0.5)))` divise
`noise` par deux. Sur un agent, chaque réseau applique la fonction à sa propre valeur :
`(noiser agent :noise-som (lambda (x) (* x 0.5)))` divise par deux le `noise-som` de chaque `rosom`, quelle qu'en
soit la valeur. La fonction est appliquée une fois, au moment du réglage ; on ne peut pas l'envoyer en OSC.

Pour un `agent` :
- `temperature` et `noise` sont réglés sur l'agent lui-même, qui les propage à ses réseaux selon ses règles de propagation
  (`:arret`, `:facteur`...), comme `(setf (temperature agent) ...)` ;
- les autres réglages vont, tels quels, à chacun de ses réseaux qui les lit, et aux agents qu'il contient ;
- un réglage qu'aucun réseau ne lit est ignoré, avec un avertissement.

Dans le code de 2001-2003 (`legacy/`), `noiser` était l'ancien nom de `noise` `(x p)`, qui bruite une valeur : un fichier
ancien qui l'appelle doit être corrigé en `noise` avant d'être rejoué.

Une classe qui lit un autre réglage de bruit, dans neuromuse ou ailleurs, ajoute une méthode à `noise-settings` ; le
réglage doit être le nom d'un accesseur qu'on peut régler par `setf`.

## Des réglages qui changent pendant le jeu : le programme `noiser-fct`

`noiser-fct` est un programme de hasard : des réglages, chacun avec une fonction du réseau. Au début de chaque pas, chaque
fonction reçoit le réseau et rend la valeur du réglage :

```lisp
(setf (noiser-fct r) (list :temperature (lambda (r) (/ 0.1 (1+ (epoch r))))))   ; un recuit selon l'époque
(setf (noiser-fct r) (list :noise (lambda (r) (* 0.2 (current-error r)))))    ; le bruit suit l'erreur
(setf (noiser-fct r) nil)                                                    ; plus de programme
```

- **Le pas** est celui des mesures d'état (doc/info-etat.md) : `learn`, `run-mlp`, `find-winner`, `run-esn`… Un pas qui
  en appelle un autre sur le même réseau (un `learn` qui appelle `run-mlp`) ne compte qu'une fois.
- **Une fonction qui rend `nil`** laisse le réglage tel quel : un programme peut n'agir que dans certains cas.
- **Les clés** sont celles de `noiser` : un réglage que le réseau ne lit pas est retiré du programme, avec un
  avertissement ; une valeur qui n'est pas une fonction (une lambda, `#'f` ou le nom d'une fonction) est une erreur.
- **Une fonction qui signale une erreur** est retirée du programme, avec un avertissement, et le pas continue : une
  erreur ne casse pas un pas en concert.
- **Sur un agent**, `(setf (noiser-fct agent) ...)` donne à chacun de ses réseaux les entrées qu'il lit, y compris
  `temperature` et `noise`, sans passer par les règles de propagation. Chaque fonction reçoit alors le réseau, pas l'agent.
  Le programme d'un réseau est remplacé par celui que l'agent lui donne.
- **Sans programme** (le défaut), rien n'est appelé et le pas est le même qu'avant.
- Le programme n'a pas d'initarg et `save` ne l'écrit pas : une lambda ne se relit pas. Il ne se règle pas en OSC.

## Venir de v2026.12.2 ou d'avant

La version v2026.12.2 est la dernière à garder les anciens noms. Ils n'existent plus ensuite, sans alias :

| Jusqu'à v2026.12.2 | Maintenant | Remarque |
|---|---|---|
| `net-temp` | `temperature` | même loi, mêmes tirages |
| `temp` | `noise` | même loi, mêmes tirages |
| `temp` d'une `som`, d'un `rosom`, d'un `neuron` | `temperature` | **diviser la valeur par 2** : `temp` tirait entre −p/2 et +p/2 |
| `bruit-poids` (`rosom` `:kaipainen-1997`) | `temperature` | même loi ; agit aussi sur `activation` |
| `temp-som`, `temp-rosom` | `noise-som`, `noise-rosom` | même loi, mêmes tirages |
| `(noise r p)` sur un réseau, `bruiter-connexions` | `(temperature r p)` | |
| `:temp` des fonctions de transfert | `:noise` | |
| `echantillonner ... :temperatures` | `:bruits` | |

Un agent propage maintenant `temperature` jusqu'à ses `rosom`, qui ne lisaient pas `net-temp`. Pour un
`:kaipainen-1997`, elle agite les poids appris : `(setf (regle-propagation agent 'temperature) ...)` permet de
l'écarter.

**Un réseau sauvegardé** par une ancienne version ne se recharge pas tel quel. `tools/convertir-temp.lisp` en écrit une
copie aux noms actuels, sans toucher à l'original :

```lisp
(asdf:load-system :neuromuse)
(load "tools/convertir-temp.lisp")
(neuromuse::convertir-temp "mon-reseau.lisp")   ; écrit mon-reseau-converti.lisp
```

Il traite ce qu'écrit `save`, et signale les anciens noms qu'il laisse. Un patch Pd ou Max qui envoie
`/neuromuse/control net-temp` ou `temp` doit être corrigé à la main.

## Ce qui n'est pas fait

- **Le choix de la loi.** Elle est fixée par classe. Un réglage `loi-bruit` (uniforme, gaussien, multiplicatif
  w (1 + ε), qui garde les poids nuls à zéro sans règle à part) reste à faire.
- **Le moment du tirage.** Pour le `mlp`, le `transformer` et le `lenet`, la température pendant `learn` est proportionnelle à
  `learn-fact` ; pour l'`esn`, elle est la même pendant `run-esn` et `learn` ; les mémoires associatives
  n'agitent que le rappel. Un réglage commun (pendant le jeu, pendant l'apprentissage, les deux) reste à faire.
- **Le bruit d'état** de Jaeger pour l'`esn` (un bruit sur l'état du réservoir pendant l'apprentissage, pour une boucle
  fermée plus robuste).
- **Les lois du `rosom`** : `noise-som` et `noise-rosom` tirent entre −p/2 et +p/2, `temperature` entre −p et +p.
