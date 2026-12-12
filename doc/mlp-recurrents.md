# Les réseaux de neuromuse et les MLP récurrents

*Décembre 2026. Code : `src/mlp.lisp` (`mlp`, `rmlp`) ; inventaire de tout `src/`.*

Ce document fait deux choses. Il donne d'abord l'inventaire à jour des classes de réseaux de neuromuse, puis il décrit
les MLP récurrents : le `rmlp` actuel, qui est un réseau d'Elman, et la façon dont un réseau de Jordan doit y être
ajouté. La partie sur Jordan décrit une conception retenue le 12 décembre 2026, **pas encore implémentée**.

## 1. Inventaire des classes de réseaux

Tous les réseaux descendent de la classe de base `ann` (`src/neuromuse-main.lisp`), qui porte ce qu'ils partagent :
`net`, `input`, `output`, `goal`, `learn-fact`, `temp`, `net-temp`, `history-error`, les démons UDP. La cellule
`neuron` n'est pas un réseau : c'est l'unité dont les cartes sont faites. Chaque réseau apprend un pas par `learn`, qui
rend l'instance.

### Perceptrons et rétropropagation

| Classe | Fichier | Dérive de | Ce que c'est |
|---|---|---|---|
| `perceptron` | `perceptron.lisp` | `ann` | Perceptron à une couche. Règle `:rosenblatt` (Widrow-Hoff, 1999) ou `:calcraft` (perceptron à marge, Calcraft et al. 2009) |
| `mlp` | `mlp.lisp` | `ann` | Perceptron multicouche, rétropropagation |
| `rmlp` | `mlp.lisp` | `mlp` | MLP récurrent à la Elman : une ou plusieurs couches cachées réinjectées en entrée au pas suivant (section 2) |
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

- `observateur` (`observateur.lisp`) dérive de `ann`, mais c'est un auditeur statistique : il mesure la surprise,
  l'incertitude et l'information prédictive d'une suite d'événements (Abdallah et Plumbley 2009 ; voir
  [dynamique-information.md](dynamique-information.md)).
- `agent` (`agent.lisp`) n'est pas un `ann` : c'est un conteneur qui embarque plusieurs réseaux et leur transmet ses
  réglages (température, verbosité…), à la main ou par OSC. Ses modes sont définis là où leur classe est écrite ;
  aucun dans ce dépôt.

## 2. Le `rmlp` actuel : un réseau d'Elman

Un réseau récurrent garde un **contexte** : un vecteur calculé au pas précédent et ajouté à l'entrée du pas courant.
Elman (1990) recopie dans le contexte l'activation d'une couche cachée ; Jordan (1986), celle de la sortie. Le `rmlp`
de neuromuse est un réseau d'Elman ; [rmlp-elman-vs-jordan.md](rmlp-elman-vs-jordan.md) le vérifie par la structure
et par une tâche de mémoire.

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
- **`run-mlp`** fait la même propagation, sans apprendre, et **met aussi le contexte à jour**. Appeler `learn` puis
  `run-mlp` sur le même pas fait donc avancer la mémoire deux fois : dans une boucle, il faut un seul des deux par pas.
- **Entre deux séquences**, la mémoire se remet à zéro à la main :
  `(setf (recurrent-layer-activation r) (make-list k :initial-element 0))`, k la taille du contexte. Une séquence
  doit être présentée dans l'ordre, alors que les exemples d'un `mlp` peuvent être mélangés.
- Depuis le 12 décembre 2026, la dérivée de la fonction de transfert est calculée depuis les sommes pondérées et
  tient compte de la pente `slope`, et `run-mlp` applique la pente aux couches cachées comme `learn`. Les réseaux
  à plus de deux couches cachées lisaient la mauvaise couche dans `learn` du `mlp` ; c'est corrigé (le `rmlp` lisait
  la bonne).

## 3. Ajouter Jordan : une classe pour tous les MLP, ou un `rmlp` à deux variantes ?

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

### Le `rmlp` à deux variantes : retenu

Puisque Elman et Jordan ne diffèrent que par la couche recopiée dans le contexte, deux sous-classes dupliqueraient
le même code. Le `learn` du `rmlp` rassemble déjà les couches à recopier dans une liste : il suffit qu'il puisse y
mettre aussi la sortie. Le `rmlp` sera donc étendu ainsi (noms de slots provisoires) :

- **`recurrent-layer`** accepte, en plus des indices de couches cachées, `:sortie`. Avec `:sortie` seul, c'est un
  réseau de Jordan ; une liste comme `(0 :sortie)` recopie à la fois une couche cachée et la sortie, ce qu'on appelle
  parfois un réseau multi-récurrent. La taille du contexte devient la somme des tailles recopiées, sortie comprise.
- **Un amortissement μ**, 0 par défaut : c ← μ·c + (1 − μ)·a, a l'activation recopiée. À 0, le contexte est une
  simple copie, comme aujourd'hui ; il vaut aussi pour Elman, dont le contexte devient alors une trace à fuite des
  activations passées.
- **Le forçage par la cible**, une option qui ne porte que sur la part `:sortie` du contexte : à l'apprentissage,
  c'est `goal` (éventuellement bruité) qui entre dans le contexte, et non la sortie calculée ; au jeu (`run-mlp`),
  c'est toujours la sortie du réseau.

Ce choix ne casse rien. Avec les valeurs par défaut (indices de couches cachées, μ = 0, pas de forçage), un `rmlp`
reste un réseau d'Elman qui apprend exactement les mêmes bits. Les `rmlp` sauvegardés, `make-rMLP` et le nom `rmlp`
restent valables ; une variante se règle comme n'importe quel slot, à la main ou par OSC, sans changer de classe.

À l'implémentation : contrôler le gradient contre des différences finies, comme pour le `mlp`, et reprendre pour
Jordan la tâche de mémoire de [rmlp-elman-vs-jordan.md](rmlp-elman-vs-jordan.md).

## Références

- Elman, J. L. (1990). Finding structure in time. *Cognitive Science*, 14(2), 179-211.
- Jordan, M. I. (1986). *Serial order: a parallel distributed processing approach*. Rapport ICS 8604, Institute for
  Cognitive Science, University of California, San Diego.
- Williams, R. J. et Zipser, D. (1989). A learning algorithm for continually running fully recurrent neural networks.
  *Neural Computation*, 1(2), 270-280.
