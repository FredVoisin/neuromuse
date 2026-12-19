# Les réseaux de neuromuse et les MLP récurrents

*Décembre 2026. Code : `src/mlp.lisp` (`mlp`, `rmlp`) ; inventaire de tout `src/`.*

Ce document fait deux choses. Il donne d'abord l'inventaire à jour des classes de réseaux de neuromuse, puis il décrit
les MLP récurrents : le `rmlp`, réseau d'Elman depuis toujours, et depuis le 12 décembre 2026 aussi réseau de Jordan,
ou les deux à la fois.

## 1. Inventaire des classes de réseaux

Tous les réseaux descendent de la classe de base `ann` (`src/neuromuse-main.lisp`), qui porte ce qu'ils partagent :
`net`, `input`, `output`, `goal`, `learn-fact`, `temperature`, `noise`, `history-error`, les démons UDP. La cellule
`neuron` n'est pas un réseau : c'est l'unité dont les cartes sont faites. Chaque réseau apprend un pas par `learn`, qui
rend l'instance.

### Perceptrons et rétropropagation

| Classe | Fichier | Dérive de | Ce que c'est |
|---|---|---|---|
| `perceptron` | `perceptron.lisp` | `ann` | Perceptron à une couche. Règle `:rosenblatt` (Widrow-Hoff, 1999) ou `:calcraft` (perceptron à marge, Calcraft et al. 2009) |
| `mlp` | `mlp.lisp` | `ann` | Perceptron multicouche, rétropropagation |
| `rmlp` | `mlp.lisp` | `mlp` | MLP récurrent : une ou plusieurs couches cachées (Elman), la sortie (Jordan), ou les deux, réinjectées en entrée au pas suivant (sections 2 et 3) |
| `transformer` | `transformer.lisp` | `ann` | Décodeur à auto-attention causale multi-têtes (Vaswani et al. 2017), fenêtre glissante pour le temps réel |
| `lenet` | `cnn.lisp` | `cnn` | Réseau convolutif à rétropropagation (famille LeCun) : convolutions causales ou non, dilatées, pooling, en 1D ou 2D |
| `neocognitron` | `cnn.lisp` | `cnn` | Fukushima 1980, sans supervision : couches de cellules S et C, invariant par décalage |

`cnn` est la classe commune de `lenet` et `neocognitron`, sans réseau propre.

### Cartes auto-organisatrices

| Classe | Fichier | Dérive de | Ce que c'est |
|---|---|---|---|
| `som` | `som.lisp` | `ann` | Carte de Kohonen. Grille carrée ou hexagonale, bornée ou en tore ([distances et topologies](som-distances.md)) |
| `rosom` | `rosom.lisp` | `som` | SOM récurrente oscillante : une carte de contenu et une carte de contexte, dont les gagnants se synchronisent |

`som` a aussi des modes optionnels, réglés sur la même classe :
- STDP sur les synapses d'entrée, règle multiplicative ou additive ;
- comparaison des poids avec la trace des entrées passées ;
- réponse intègre-et-tire, `:reponse :potentiel`.

### Mémoires associatives

`memoire-associative` (`hopfield.lisp`) est la classe commune de ces sept réseaux, sans réseau propre. Voir
[memoires-associatives.md](memoires-associatives.md).

| Classe | Fichier | Dérive de | Ce que c'est |
|---|---|---|---|
| `auto-assoc` | `auto-assoc.lisp` | `memoire-associative` | Auto-associateur linéaire appris par Widrow-Hoff (2001) ; règle d'apprentissage modifiable |
| `hopfield` | `hopfield.lisp` | `memoire-associative` | Hopfield classique : apprentissage de Hebb, rappel par seuil |
| `hopfield-creux` | `hopfield.lisp` | `hopfield` | Règle du perceptron (Calcraft et al. 2009), connexions creuses en « petit monde » |
| `hopfield-sequence` | `hopfield.lisp` | `hopfield-creux` | Hebb asymétrique : apprend et rejoue des suites de motifs |
| `hopfield-moderne` | `hopfield.lisp` | `hopfield` | Mémoire associative dense (Krotov et Hopfield 2016 ; Ramsauer et al. 2021) : rappel par attention sur les motifs stockés |
| `hopfield-boltzmann` | `hopfield.lisp` | `hopfield` | Rappel stochastique à température, recuit possible |
| `hopfield-continu` | `hopfield.lisp` | `hopfield` | Hopfield 1984 : sorties graduées entre 0 et 1, dynamique continue, points fixes appris |

### Ce qui n'est pas un réseau de neurones

- `observateur` (`observateur.lisp`) est un auditeur statistique : il mesure la surprise, l'incertitude et
  l'information prédictive d'une suite d'événements (Abdallah et Plumbley 2009 ; voir
  [dynamique-information.md](dynamique-information.md)). Il a dérivé de `ann` jusqu'au 16 décembre 2026 ; c'est
  maintenant le mode `:observateur` d'`agent`, et un réseau peut porter ses propres observateurs.
- `agent` (`agent.lisp`) n'est pas un `ann` : c'est un conteneur qui embarque plusieurs réseaux et leur transmet ses
  réglages (température, verbosité…), à la main ou par OSC. Ses modes sont définis là où leur classe est écrite ;
  aucun dans ce dépôt.

## 2. Le `rmlp` : un réseau d'Elman, par défaut

Un réseau récurrent garde un **contexte** : un vecteur calculé au pas précédent et ajouté à l'entrée du pas courant.
Elman (1990) recopie dans le contexte l'activation d'une couche cachée ; Jordan (1986), celle de la sortie. Par
défaut, le `rmlp` de neuromuse est un réseau d'Elman. La section 3 décrit les variantes de Jordan, la section 4 ce
que chacune sait retenir ; [rmlp-elman-vs-jordan.md](rmlp-elman-vs-jordan.md) (en anglais) reprend ces vérifications.

### Ce qu'il ajoute au `mlp`

| Slot | Contenu |
|---|---|
| `recurrent-layer` | L'indice de la couche cachée réinjectée (0 = la première), ou une liste d'indices : leurs activations, dans l'ordre des couches, mises bout à bout |
| `recurrent-layer-activation` | Le contexte : ce qui sera ajouté à l'entrée au pas suivant |

```lisp
(make-rMLP r 4 2 0 12)          ; 4 entrées, 2 sorties, une couche cachée de 12, réinjectée
(make-rMLP r 4 2 (0 1) 12 12)   ; deux couches cachées, toutes deux réinjectées
```

La première matrice de poids a donc `in-size` + (taille du contexte) colonnes : le contexte est traité comme des
entrées de plus.

### Ce qu'il fait à chaque pas

- **`learn`** propage l'entrée et le contexte, recopie la ou les couches choisies dans le contexte pour le pas
  suivant, puis rétropropage l'erreur sur ce seul pas. Il n'y a pas de rétropropagation à travers le temps
  (*backpropagation through time*) : comme chez Elman (1990), le contexte n'est qu'une entrée de plus pour la
  correction des poids, et l'erreur ne remonte pas aux pas précédents.
- **`run-mlp`** fait la même propagation, sans apprendre, et **met aussi le contexte à jour** : c'est un pas de jeu.
  Mais juste après `learn`, sans nouvelle entrée (`setf input`) entre les deux, `run-mlp` recalcule le pas de `learn`,
  avec le même contexte et les poids corrigés, **sans avancer la mémoire une seconde fois** (slots `meme-pas` et
  `contexte-utilise`). Avant le 12 décembre 2026, ce `run-mlp` faisait avancer la mémoire deux fois. Une nouvelle
  entrée, même de même valeur, commence un nouveau pas. Une suite de `run-mlp` sans nouvelle entrée (un réseau qui
  joue seul sur une entrée constante) avance la mémoire à chaque appel, comme toujours.
- **`run-mlp :in x`** : x est l'entrée seule, `in-size` valeurs, et le contexte lui est toujours ajouté. Avant le
  12 décembre 2026, x remplaçait l'entrée et le contexte, alors que sa longueur était contrôlée contre `in-size` :
  les poids du contexte étaient ignorés sans erreur.
- **Entre deux séquences**, la mémoire se remet à zéro à la main :
  `(setf (recurrent-layer-activation r) (make-list k :initial-element 0))`, k la taille du contexte. Une séquence
  doit être présentée dans l'ordre, alors que les exemples d'un `mlp` peuvent être mélangés.
- Depuis le 12 décembre 2026, la dérivée de la fonction de transfert est calculée depuis les sommes pondérées et
  tient compte de la pente `slope`, et `run-mlp` applique la pente aux couches cachées comme `learn`. Les réseaux
  à plus de deux couches cachées lisaient la mauvaise couche dans `learn` du `mlp` ; c'est corrigé (le `rmlp` lisait
  la bonne).

## 3. Jordan, et Jordan + Elman : un `rmlp` à variantes

### Ce qui distingue Elman et Jordan

| | Contexte au pas suivant | Taille du contexte |
|---|---|---|
| Elman (1990), le `rmlp` actuel | l'activation d'une ou plusieurs couches cachées | celle de ces couches |
| Jordan (1986) | la sortie du réseau, souvent amortie : c ← μ·c + (1 − μ)·y | celle de la sortie |

Tout le reste est identique : le contexte s'ajoute à l'entrée, la rétropropagation porte sur un seul pas, la
sauvegarde et `run-mlp` ne changent pas. Jordan a une possibilité de plus : comme sa sortie a une cible, le
contexte peut être fait, à l'apprentissage, de la **cible** plutôt que de la sortie du réseau (*teacher forcing*,
Williams et Zipser 1989), souvent bruitée pour que le réseau ne se contente pas de recopier son contexte. Un contexte
d'Elman ne peut pas être forcé : une couche cachée n'a pas de cible.

### Une seule classe pour tous les MLP : écarté

La frontière entre `mlp` et `rmlp` sépare un réseau **sans état** d'un réseau **avec état**, et cette différence
compte :
- un réseau récurrent a une mémoire qu'il faut remettre à zéro entre deux séquences, et ses pas doivent venir dans
  l'ordre ; un `mlp` peut apprendre ses exemples mélangés, et `run-mlp` y est une fonction pure ;
- le code distingue déjà les deux types : la fenêtre graphique (`src/gui.lisp`) affiche les entrées de contexte d'un
  `rmlp`, et un programme qui entraîne des réseaux traite un `rmlp` séquence par séquence ;
- `mlp` est la classe la plus utilisée. Y mettre l'état de la récurrence ferait porter du code de récurrence à chaque
  MLP, et chaque correction de la récurrence risquerait de casser les réseaux sans état.

### Le `rmlp` à variantes : retenu et implémenté (12 décembre 2026)

Puisque Elman et Jordan ne diffèrent que par la couche recopiée dans le contexte, deux sous-classes dupliqueraient
le même code. Le `learn` du `rmlp` rassemblait déjà les couches à recopier dans une liste : il y met maintenant aussi
la sortie. Ce qui a été ajouté au `rmlp` :

| Slot | Défaut | Rôle |
|---|---|---|
| `recurrent-layer` | `0` | Accepte, en plus des indices de couches cachées, `:sortie`. Avec `:sortie` seul, c'est un réseau de Jordan ; une liste comme `(0 :sortie)` recopie à la fois une couche cachée et la sortie, ce qu'on appelle parfois un réseau multi-récurrent. Le contexte met bout à bout les couches cachées désignées, dans l'ordre des couches, puis la sortie |
| `amortissement` | `0` | μ : c ← μ·c + (1 − μ)·a, a l'activation recopiée. À 0, le contexte est une simple copie, comme toujours ; vaut aussi pour Elman, dont le contexte devient une trace à fuite des activations passées |
| `forcage` | `nil` | Vrai : à l'apprentissage, la part `:sortie` du contexte reçoit `goal`, et non la sortie calculée ; au jeu (`run-mlp`), toujours la sortie du réseau. Sans effet sur Elman |
| `bruit-forcage` | `0` | Écart-type d'un bruit gaussien ajouté à la cible forcée, pour que le réseau ne se contente pas de recopier son contexte |

```lisp
(make-rMLP j 4 2 :sortie 12)        ; Jordan : la sortie (2 valeurs) réinjectée
(make-rMLP ej 4 2 (0 :sortie) 12)   ; Elman + Jordan : contexte de 12 + 2 valeurs
(setf (amortissement j) .5 (forcage j) t (bruit-forcage j) .05)
```

`make-rMLP` dimensionne le contexte et la première matrice de poids (entrée + contexte, sortie comprise). Les
réglages se font par `setf`, à la main ou par OSC, sans changer de classe.

Ce choix ne casse rien. Avec les valeurs par défaut, un `rmlp` reste un réseau d'Elman qui apprend exactement les
mêmes bits : vérifié sur un `rmlp` à deux couches cachées réinjectées, 200 pas d'apprentissage et 20 de jeu, poids
et sorties identiques avant et après le changement. Les `rmlp` sauvegardés, `make-rMLP` et le nom `rmlp` restent
valables.

### Le forçage, en clair

« Forcé » veut dire que, pendant l'apprentissage, le contexte d'un réseau de Jordan reçoit **la bonne réponse (la
cible) au lieu de sa propre sortie** : c'est le *teacher forcing* de Williams et Zipser (1989).

Sans forçage, le contexte reçoit à chaque pas ce que le réseau vient de produire, juste ou faux :

```
contexte(t+1) = sortie(t)
```

Au début de l'apprentissage, ses sorties sont encore fausses : il apprend à partir d'un contexte erroné, et chaque
erreur se propage au pas suivant.

Avec forçage, `(setf (forcage r) t)`, `learn` met dans le contexte ce que le réseau aurait dû dire :

```
contexte(t+1) = goal(t)
```

Le réseau apprend alors une correspondance propre : « si l'état précédent était A, la suite est B ». C'est comme un
professeur qui, à chaque note, rejoue la bonne avant de demander la suivante, au lieu de laisser l'élève continuer sur
sa fausse note.

**Au jeu, le forçage disparaît.** `run-mlp` met toujours la sortie du réseau dans le contexte ; de toute façon, il
n'y a plus de cible. Le réseau enchaîne sur ce qu'il produit lui-même. C'est ce que montre le cycle de la section 4 :
appris avec forçage, le réseau rejoue ensuite seul 0 1 2 0 1 2…, sans aucune aide.

**La limite.** À l'apprentissage, le réseau n'a vu que des contextes parfaits ; au jeu, ses petites erreurs entrent
dans son contexte, et il peut dériver, puisqu'il n'a jamais appris à s'en remettre. `bruit-forcage` sert à cela : un
peu de bruit gaussien ajouté à la cible forcée l'habitue à des contextes imparfaits, p. ex.
`(setf (bruit-forcage r) .05)`.

**Pourquoi pas pour Elman.** Le forçage ne porte que sur la part « sortie » du contexte : une couche cachée n'a pas de
cible, on ne peut pas lui dire ce qu'elle aurait dû être. Dans un `rmlp` Elman + Jordan forcé, la part cachée du
contexte reste l'activation calculée, la part sortie reçoit la cible.

### Ce qui est vérifié (`tests/neuromuse.lisp`)

- Les tailles : contexte de 2 pour un Jordan à 2 sorties, de 4 + 2 pour Elman + Jordan, première matrice de 3 + 2
  colonnes.
- Le contexte : la sortie du pas (Jordan) ; les couches cachées puis la sortie (Elman + Jordan) ; μ·c + (1 − μ)·y
  sur deux pas (amortissement 0,5) ; la cible après `learn` (forçage).
- `learn` puis `run-mlp` sans nouvelle entrée : la mémoire n'avance qu'une fois, avec le contexte de `learn` ; une
  nouvelle entrée la fait avancer.
- Le gradient d'un `rmlp` Elman + Jordan à deux couches cachées, pente 2,5 : la correction de `learn` contre −dE/dw
  en différences finies, contexte fixé, écart relatif sous 10⁻⁶. Comme avant, la rétropropagation ne porte que sur un
  pas : le contexte est une entrée.
- Un Jordan forcé à entrée constante apprend un cycle de trois états (one-hot), puis le rejoue seul, en boucle sur ses
  propres sorties : 0 1 2 0 1 2. Un `mlp` à entrée constante ne le peut pas, faute de mémoire.

### Le détail du code

- **`rmlp-taille-memoire recurrent-layer hidden &optional out`** : la taille du contexte, somme des tailles de ce que
  désigne `recurrent-layer` (`:sortie` compte pour `out`). `make-rMLP` et `clear` s'en servent pour dimensionner le
  contexte et la première matrice de poids ; `clear` échouait jusqu'ici quand `recurrent-layer` était une liste.
- **`couche-recurrente-p mlp couche`** (une couche cachée est-elle réinjectée ?) et **`sortie-recurrente-p mlp`** (la
  sortie l'est-elle ?).
- **`rmlp-nouveau-contexte mlp caches sortie &optional cible`** : le contexte du pas suivant, la seule fonction qui le
  calcule, appelée par `learn` (avec la cible) et par `run-mlp` (sans). Elle met bout à bout les activations cachées
  et la sortie — ou la cible si `forcage` est vrai, plus `bruit-forcage` · N(0, 1) par composante (`tirage-normal`,
  Box-Muller) —, puis amortit le tout par μ. Si la taille du contexte présent ne correspond pas (un contexte encore
  vide), elle rend la copie sans amortir.
- **Un pas, `learn` puis `run-mlp`.** `learn` garde dans `contexte-utilise` le contexte avec lequel il a calculé, et
  met `meme-pas` à vrai. Un `run-mlp` sans argument qui suit voit `meme-pas` : il recalcule avec `contexte-utilise`,
  rend la sortie avec les poids corrigés, remet `meme-pas` à faux et ne touche pas au contexte. Une méthode `:after`
  sur `(setf input)` remet aussi `meme-pas` à faux : c'est ainsi qu'une nouvelle entrée commence un nouveau pas.
  `run-mlp :in x` ne regarde pas `meme-pas`, c'est toujours un pas nouveau.
- **Le forçage n'agit que dans `learn`** : le contexte construit par `run-mlp` contient toujours la sortie du réseau.
  Un réseau entraîné avec forçage joue donc sur ses propres sorties, ce qui est le but (le rejeu du cycle,
  section 4) mais aussi la limite connue du forçage : au jeu, les erreurs du réseau entrent dans son contexte alors
  qu'il n'en a jamais vu à l'apprentissage. `bruit-forcage` sert à l'y habituer.
- **Sauvegarde** : `save` écrit les slots d'un `mlp`/`rmlp`, dont `recurrent-layer`, le contexte, `amortissement`,
  `forcage` et `bruit-forcage`, mais pas `contexte-utilise` ni `meme-pas`, qui ne servent qu'entre deux appels. Un
  `rmlp` sauvegardé ne se rechargeait pas jusqu'au 12 décembre 2026 : le fichier reconstruisait un `mlp`, qui refusait
  les slots du `rmlp`. Il écrit maintenant la classe de l'instance ; testé, le réseau relu fait le même pas suivant.

## 4. Ce que chaque variante sait retenir

Deux petites tâches, dans [examples/rmlp-elman-jordan.lisp](../examples/rmlp-elman-jordan.lisp) (quelques secondes ;
une couche cachée, taux d'apprentissage 0,3, 5 graines) :

- **Copie retardée** : des bits tirés au hasard, indépendants ; la cible est l'entrée du pas précédent,
  `cible(t) = entrée(t − 1)`. L'entrée courante ne dit rien de la cible : sans mémoire, on reste au hasard (0,5).
  Une entrée, une sortie, 4 cellules cachées ; 40 passes sur 400 bits, test sur 400 autres.
- **Cycle** : entrée constante, cibles `(1 0 0) (0 1 0) (0 0 1)` en boucle. Après l'apprentissage (300 passes sur
  6 pas), le réseau joue seul 12 pas, depuis un contexte nul, sur ses propres sorties ; le score est la part des pas
  dans la bonne phase. Sans mémoire, la sortie est toujours la même : 1/3. Une entrée, 3 sorties, 6 cellules cachées.

| Réseau | Copie retardée, par graine | moyenne | Cycle, moyenne (par graine) |
|---|---|---|---|
| `mlp` (sans mémoire) | 0,541 0,509 0,469 0,519 0,516 | 0,511 | 0,33 (toutes 0,33) |
| Elman (`0`) | 0,997 0,882 0,719 0,995 1,000 | **0,919** | 0,53 (0,50 à 0,67) |
| Jordan (`:sortie`) | 0,697 0,622 0,449 0,516 0,516 | 0,560 | 0,43 (0,42 à 0,50) |
| Jordan forcé | 0,539 0,509 0,449 0,519 0,516 | 0,506 | **1,00** (toutes 1,00) |
| Elman + Jordan (`(0 :sortie)`) | 0,687 0,877 0,734 0,965 0,902 | 0,833 | 0,55 (0,50 à 0,67) |
| Elman + Jordan forcé | 0,682 0,987 0,980 0,995 0,997 | **0,928** | **1,00** (toutes 1,00) |

- **Elman retient ce qu'il a vu.** Son activation cachée en t − 1 dépend de l'entrée en t − 1 : la copie retardée
  est à sa portée. Le score varie beaucoup d'une graine à l'autre (0,72 à 1,00).
- **Jordan retient ce qu'il a dit.** Son contexte est sa sortie précédente, que l'apprentissage pousse vers la cible
  précédente, `entrée(t − 2)` : l'entrée dont il a besoin, `entrée(t − 1)`, n'y est pas. Forcé, le contexte est
  exactement `entrée(t − 2)`, et le score tombe au hasard. Non forcé, un peu de l'entrée précédente passe par la
  sortie : 0,56.
- **Le cycle, c'est l'inverse.** Chaque cible découle de la précédente. Un Jordan forcé apprend exactement cette
  correspondance, puis rejoue seul le cycle sur ses propres sorties, pour chaque graine. Elman ne peut se servir que
  d'états cachés qui, par chance, distinguent les phases : la rétropropagation sur un pas ne lui apprend pas à les
  former. Le Jordan non forcé apprend sur ses propres sorties, encore imprécises.
- **Elman + Jordan forcé fait les deux** : 0,93 sur la copie retardée, 1,00 sur le cycle.

Ce sont de petites tâches, apprises sur un pas : elles montrent ce que chaque contexte peut porter, pas quelle
variante vaut mieux sur des données réelles. Pour un réseau qui doit **jouer seul** une séquence apprise (prédire la
trame suivante, puis la prendre comme entrée), le forçage est ce qui permet à Jordan d'apprendre la séquence ;
pour un réseau qui doit **réagir** à une entrée qui change, la mémoire des entrées d'Elman est la plus utile.

## 5. Ajouter de la mémoire : plus de cellules ou plus de couches ?

*Question posée par Fred le 16 décembre 2026, devant un `rmlp` Elman + Jordan qui jouait seul une pièce apprise et
dont le contexte oubliait en deux pas environ.*

Ni l'un ni l'autre, d'abord : le manque de mémoire du `rmlp` vient surtout de sa façon d'apprendre, pas de sa taille.

**Pourquoi.** Le `rmlp` apprend par rétropropagation sur un seul pas, sans rétropropagation dans le temps (BPTT ;
voir la section 2). Le contexte, c'est-à-dire la couche cachée et la sortie du pas précédent, y est traité comme une
entrée de plus. Le gradient ne dit jamais au réseau de garder une information pour plus tard : une trace d'un pas
plus ancien ne survit que si elle se trouve servir à prédire le pas suivant.

- **Plus de cellules** donne plus de place pour garder le passé, mais aucune raison de le garder. L'effet est possible
  mais incertain : il n'a pas été mesuré.
- **Plus de couches cachées** rend la transformation de chaque pas plus riche, pas la mémoire plus longue. On peut
  renvoyer plusieurs couches dans le contexte (`recurrent-layer '(0 1 :sortie)`), mais elles viennent toutes du pas
  précédent : l'horizon ne change pas.

**Ce qui allonge vraiment la mémoire**, du plus simple au plus lourd :

1. **Le contexte amorti**, le slot `amortissement` μ (section 3) : c ← μ·c + (1 − μ)·a. C'est une trace explicite des
   pas passés, qui s'efface en environ 1/(1 − μ) pas : μ = 0,7 garde environ 3 pas. Il n'y a rien à coder, seulement
   un réglage. Avec une couche cachée saturée, la moyenne des codes binaires récents fait une trace lisible. Le
   revers : les pas récents se mélangent.
2. **Une fenêtre explicite en entrée** : donner en entrée les k pas précédents, et pas seulement le pas courant. C'est
   le moyen le plus sûr de séparer deux situations dont l'entrée courante est la même mais la suite différente, si k
   suffit. Le coût : la taille de l'entrée est multipliée par k + 1.
3. **La rétropropagation dans le temps** (Werbos 1990), à ajouter au `rmlp` : le réseau apprendrait lui-même ce qu'il
   faut garder. C'est la vraie correction, mais c'est un vrai chantier dans `mlp.lisp`. Pas fait.
4. **Une autre architecture de neuromuse dont la mémoire est une fenêtre** : le `transformer` (`window`, attention sur
   toute la fenêtre) ou un `lenet` causal, dont le champ récepteur fixe l'horizon.

**Combien de mémoire faut-il ?** Cela se mesure sans rien apprendre, directement sur la séquence à apprendre. Pour
chaque pas, on cherche le nombre minimal de pas précédents qui rend la suite unique, c'est-à-dire l'ordre de Markov
nécessaire à cet endroit. Si toutes les ambiguïtés se lèvent avec 3 ou 4 pas, on sait quelle fenêtre ou quel μ viser.
S'il en faut beaucoup plus, aucune de ces solutions simples ne suffira, et il faudra une mémoire d'une autre forme,
par exemple une structure (gestes, sections) donnée en entrée ou prédite.

## Références

- Elman, J. L. (1990). Finding structure in time. *Cognitive Science*, 14(2), 179-211.
- Jordan, M. I. (1986). *Serial order: a parallel distributed processing approach*. Rapport ICS 8604, Institute for
  Cognitive Science, University of California, San Diego.
- Werbos, P. J. (1990). Backpropagation through time: what it does and how to do it. *Proceedings of the IEEE*,
  78(10), 1550-1560.
- Williams, R. J. et Zipser, D. (1989). A learning algorithm for continually running fully recurrent neural networks.
  *Neural Computation*, 1(2), 270-280.
