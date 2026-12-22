# fperceptron : un perceptron dans Max (2002–2003)

*Décembre 2026. Archive : les abstractions Max d'origine, `fperceptron v. 1.1`, signées « fred voisin, 2002/2003 —
www.neuromuse.org » (fichiers datés de mai 2003).*

<p align="center">
  <a href="../img/fperceptron1.png"><img src="../img/fperceptron1.png" alt="Le patch Max « Pattern recognition with a perceptron » (fred voisin, 2002/2003)" width="800"></a><br>
  <sub>Le patch d'exemple « Pattern recognition with a perceptron » : dix chiffres à apprendre, en haut ;
  <code>fperceptron_net</code>, <code>fperceptron_run</code> et <code>fperceptron_learn</code>, au centre ;
  la sortie décodée, en bas.</sub>
</p>

*fperceptron* est le perceptron de neuromuse transposé dans Max, en 2002–2003 : le premier passage du réseau hors de
Lisp, avant les portages du MLP et des cartes auto-organisatrices dans Max et Pure Data de 2004 (voir
[HISTORY.md](HISTORY.md)). Il tient en trois abstractions, écrites avec les objets standard de Max (`coll`, `zl`,
`uzi`, `expr`) et les *Lobjects* de Peter Elsea (`Ladd`, `Lmult`, `Lsub`, `Lsum`, qui calculent sur des listes), et en
un patch d'exemple qui apprend à reconnaître des chiffres.

## Le patch d'exemple

Le patch se lit en cinq étapes, numérotées dans la capture :

1. **Envoyer les motifs et les réponses** : un `metro 100` et un `counter 0 9` parcourent les dix chiffres ; chacun
   envoie son motif (`s pattern`) et la réponse attendue (`s answer`).
2. **Lancer l'apprentissage** : interrupteur *learn on/off* et curseur du taux d'apprentissage (*learning factor*,
   ici 0,06371) ; l'erreur courante s'affiche sous `fperceptron_learn`.
3. **Attendre et regarder** : `fperceptron_run` calcule la sortie, `p decode` la traduit en chiffre (*DECODED
   output*), et l'un des dix boutons du bas s'allume.
4. **Quand le perceptron répond juste, arrêter l'apprentissage**, puis sauver les poids (`; net save`).
5. **Jouer** : présenter un « 5 » avec des fautes, pour éprouver la généralisation (*to test inference*).

Les chiffres sont dessinés sur une **rétine de 4 × 5 cellules** (20 entrées), une sortie par chiffre (10 sorties,
codage « un parmi dix ») : `fperceptron_net net numbers 20 10`. Dans la capture, les boîtes de message replient les
20 valeurs trois par trois, et le dessin ne se voit pas ; le voici, ligne par ligne, tel que le patch l'envoie :

```
0       1       2       3       4       5       6       7       8       9       « 5 » avec fautes
####    ...#    ####    ####    #...    ####    ####    ####    ####    ####    ####
#..#    ...#    ...#    ...#    #...    #...    #...    #..#    #..#    #..#    #...
#..#    ...#    ####    ####    #..#    ####    ####    ...#    ####    ####    ##.#
#..#    ...#    #...    ...#    ####    ...#    #..#    ...#    #..#    ...#    ...#
####    ...#    ####    ####    ...#    ####    ####    ...#    ####    ####    ##.#
```

(Le perceptron de mars 1999, en Lisp, apprenait déjà des chiffres, sur une rétine de 5 × 6 : voir
[perceptron.md](perceptron.md).)

## Les trois abstractions

**`fperceptron_net <nom> <fichier_de_poids> <entrées> <sorties>`** tient le réseau : les poids sont rangés dans un
`coll`, une ligne par neurone de sortie, et lus ou écrits dans un fichier (messages `load`, `save`). Tout passe par
des `send`/`receive` au nom du réseau, si bien que les trois abstractions et le patch communiquent par ce seul nom :
`; net init`, `; net save`, `; net temp 0.1`, `; net learn on`. `init` tire chaque poids au hasard, uniformément entre
−0,3 et 0,3.

**`fperceptron_run <nom> <entrées> <sorties>`** calcule la sortie : pour chaque neurone j, la somme pondérée des
entrées passe par une logistique, avec un biais et une pente réglables (entrées *bias* et *slope* du patch) :

o_j = 1 / (1 + exp(−(Σ_i w_ij · x_i − biais) / pente))

C'est la convention de `logistic` dans neuromuse aujourd'hui (`src/maths.lisp`) : le seuil est retranché, la pente
divise. Une pente nulle est remplacée par 0,000001.

**`fperceptron_learn <nom>`** apprend : pour chaque sortie j, l'écart entre la réponse attendue t_j et la sortie o_j,
multiplié par le taux d'apprentissage l et par le motif d'entrée, s'ajoute aux poids du neurone :

w_ij ← w_ij + l · (t_j − o_j) · x_i

C'est la règle de Widrow-Hoff, la même que la fonction `widrow-hoff` de `src/maths.lisp`, appliquée ici à la sortie
logistique (sans la dérivée de la logistique). L'erreur affichée est |Σ_j (t_j − o_j)|, la valeur absolue de la somme
des écarts : des écarts de signes opposés s'y compensent, si bien qu'une erreur nulle ne garantit pas que chaque
sortie soit juste ; la sortie décodée le dit.

**La température.** Le message `temp` ajoute aux poids lus des valeurs au hasard (uniformes entre −0,3 et 0,3,
multipliées par la température), « pour éviter les mauvais minima (locaux) pendant l'apprentissage », dit le patch.
C'est l'ancêtre du réglage `temperature` de neuromuse, qui agite les connexions (voir
[temperature.md](temperature.md)).

## Aujourd'hui

Le perceptron de neuromuse est la classe `perceptron` (`src/perceptron.lisp`), avec la règle de Rosenblatt de 1999
sur une sortie à seuil, ou la règle à marge de Calcraft et al. (2009) : voir [perceptron.md](perceptron.md). Un réseau
de neuromuse peut aussi dialoguer avec Max ou Pd en temps réel, par UDP ou par OSC (voir
[opensoundcontrol.md](opensoundcontrol.md)) : le calcul reste alors en Lisp, quand fperceptron le faisait dans Max.
