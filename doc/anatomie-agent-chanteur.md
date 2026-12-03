# Anatomie d'un agent chanteur : to deep or not to deep ?

**Frédéric Voisin** · [ORCID 0000-0002-7879-5304](https://orcid.org/0000-0002-7879-5304)

*Exemple indicatif, décembre 2026.* Ce document décrit les principes d'un agent produit par programmation génétique
d'agents 'oiseaux' de neuromuse, **avec les éléments de code existant dès l'origine du projet (~2000)**.

<p align="center">
  <img src="../img/anatomie-agent-chanteur.svg" alt="Graphe de l'agent pinson-muscles-lamarck-2-evolue : quatre réseaux en série (mlp 13, mlp 19, rmlp 15, mlp 14), chacun dans un cadre, couches en colonnes, synapses colorées du bleu au rouge selon leur poids" width="100%">
</p>

<p align="left"><b>Note :</b> L'agent <code>pinson-muscles-lamarck-2-evolue</code> a été obtenu en 2,6 heures de calcul 
(15 générations de 20 individus, 4 fils de calcul, sur un MacBook Pro Intel i9 de 2019 avec 4 essais en parallèle).
En 2001, sur un Macbook Pismo G3, 3 à 5 semaines de calcul continu auraient été nécessaires pour faire cette expérience.
Graphe dessiné par <code>write-agent-dot</code> : un cadre par réseau, de gauche à droite dans l'ordre du flux ;
les synapses vont du bleu (poids négatifs) au rouge (poids positifs) en passant par le vert pâle (≈ 0), avec une échelle 
propre à chaque réseau. En ouvrant l'image seule dans un navigateur, le poids exact de chaque synapse s'affiche au survol.</p>

## L'expérience

Des enregistrements de chants de pinson ont été transcrits trame par trame (une trame toutes les 17,4 ms) en hauteur 
et niveau du pic spectral, entre 1,6 et 8,8 kHz. Ces transcriptions ont ensuite été traduites en **gestes musculaires** 
du syrinx, modélisés d'après Laje, Gardner & Mindlin (2002) : pression de l'air (P), tension et adduction des labres de 
la bronche gauche (vS, dS), ouverture du larynx (LAR) et du bec (BEC). Cette « transcription musculaire » a été obtenue 
par **analyse-synthèse** : pour chaque trame, on cherche les gestes qui, joués par le modèle à partir de son état réel 
à cet instant, redonnent la hauteur et le niveau transcrits.

Un *agent* apprend à prédire les gestes de la trame suivante à partir de ceux de la trame courante. On le juge en le
faisant chanter seul : on lui donne la première trame d'un chant, puis chaque prédiction devient sa nouvelle entrée.
Ses gestes sont alors **rendus par le modèle de syrinx**, le son obtenu est transcrit comme les enregistrements, et une
**fidélité composée** le compare au vrai chant : distance trame à trame, distance d'édition et écart d'entropie des
transcriptions en lettres, calculées avec [refrains](https://github.com/FredVoisin/refrains). 0 veut dire parfait ; la
fitness d'un agent est son pire chant sur les quatre. L'agent est donc jugé **par le son**, pas par ses gestes.

L'architecture de l'agent n'est pas fixée à l'avance. Une **GP typée** (Koza 1992, Montana 1995), en régime
stationnaire (20 individus, 15 générations), compose des réseaux de neuromuse (`mlp`, `rmlp`, `som`) avec des
opérateurs :
- `chaine` : un second réseau apprend à corriger la prédiction du premier ;
- `melange` : la moyenne de deux réseaux ;
- `horloge k` : k « bosses » gaussiennes réparties sur la durée du chant, ajoutées aux entrées, comme une horloge à la
  manière du noyau HVC des oiseaux chanteurs.

L'agent décrit ici vient d'un essai **lamarckien** : un enfant hérite des poids appris par ses parents et les affine,
au lieu de tout réapprendre comme dans le mode baldwinien (Hinton & Nowlan 1987). Certaines mutations agissent
directement sur ces poids hérités, par exemple en élargissant une couche cachée sans changer la fonction du réseau
(Net2Net, Chen et al. 2016).

## L'agent

```
(horloge 27
  (chaine (chaine (mlp 13)
                  (chaine (mlp 19) (rmlp 15)))
          (mlp 14)))
```

Quatre réseaux, chacun à une couche cachée, sont **composés en série** :

```
gestes t ─► mlp 13 ─► gestes' ─► mlp 19 ─► gestes'' ─► rmlp 15 ─► gestes''' ─► mlp 14 ─► gestes t+1
             ▲                    ▲                     ▲  └ mémoire (15)        ▲
   contexte : identité du chant (4 entrées) + horloge (27 bosses), le même pour les quatre réseaux
```

Une trame de gestes compte 5 valeurs entre 0 et 1 : P, vS, dS, LAR, BEC. La bronche droite reste fermée.

| Réseau | Entrées | Couche cachée | Sorties | Plus grand poids (\|w\|) |
|---|---|---|---|---|
| `mlp 13` | 36 = 5 (gestes) + 4 (identité du chant) + 27 (horloge) | 13 | 5 | 9,3 |
| `mlp 19` | 36 | 19 | 5 | 14,5 |
| `rmlp 15` | 36 + 15 de mémoire (sa couche cachée au pas précédent) | 15 | 5 | 8,3 |
| `mlp 14` | 36 | 14 | 5 | 6,4 |

Cela fait environ 2 700 poids. Chaque réseau reçoit le même contexte : l'identité du chant (un vecteur *one-hot*, une
entrée par chant) et les 27 bosses d'horloge. Le premier réseau prédit les gestes suivants ; chacun des trois autres
reçoit la prédiction du précédent et la corrige. Le `rmlp` est un réseau d'Elman (1990) : sa couche cachée est
recopiée et ajoutée à ses entrées au pas suivant.

Le graphe de l'agent, en tête de ce document, produit par `write-agent-dot` (un cadre par réseau, les couches en colonnes, chaque synapse
colorée selon son poids, du bleu au rouge en passant par le vert pâle, l'échelle étant propre à chaque réseau) montre
des poids marqués dans le premier réseau. Le deuxième a le plus grand poids de l'agent (14,5), mais la plupart de ses
synapses restent faibles en comparaison.

**Résultats.**
- **Fidélité par le son : 0,289**, la meilleure obtenue.
- **Réappris de zéro**, le même 'arbre' ne fait que **0,51** en moyenne sur 5 graines (0,49 à 0,57) : l'essentiel du
  résultat tient donc aux poids hérités et affinés au fil des générations, pas seulement à l'architecture.
- **Le meilleur score possible** est d'environ 0,13 : c'est celui de la transcription musculaire elle-même, jouée telle
  quelle par le syrinx.
- **À titre de comparaison**, chanter parfaitement un *autre* chant de pinson que celui demandé donnerait 0,41 à 0,51.
- **Écoute du détail** : l'agent reproduit bien la tension vS, donc les hauteurs et le contour mélodique, mais mal la
  pression P. Celle-ci, dans la transcription, alterne brutalement d'une trame à l'autre pour suivre les chutes de niveau
  rapides du pinson, l'agent manque des notes.

## Écouter l'agent : la resynthèse dans Pure Data

Pour l'écoute en temps réel, l'agent chante dans un patch Pure Data (vanilla), `syrinx-laje2002.pd`, qui implémente le
modèle de syrinx de Laje, Gardner & Mindlin (2002) : deux bronches, trachée, larynx et cavité buccale, bec. L'agent,
rechargé dans Lisp, envoie à chaque trame ses gestes complétés en 9 commandes musculaires (P, vS, dS, vTB pour chaque
bronche, LAR, BEC ; la bronche droite reste fermée), par OSC sur le port 9001 à l'adresse `/neuromuse/output`.

<p align="center">
  <img src="../img/modelLaje2002.png" alt="Fig. 3 de Laje, Gardner et Mindlin (2002) : les muscles qui commandent le syrinx en vue antéro-latérale, tL (tracheolateralis), vS (syringealis ventralis), dS (syringealis dorsalis) et dTB (tracheobronchialis dorsalis), autour de la trachée et d'une bronche" width="45%">
</p>
<p align="center"><i>Muscles du syrinx (vue antéro-latérale) : <b>vS</b>, le syringealis ventralis, qui tend les labres
et règle la hauteur ; <b>dS</b>, le syringealis dorsalis, qui les rapproche (adduction) ; <b>dTB</b>, le
tracheobronchialis dorsalis ; <b>tL</b>, le tracheolateralis. <small>Figure reproduite de Laje, R., Gardner, T. J. &amp;
Mindlin, G. B. (2002), « Neuromuscular control of vocalizations in birdsong: A model », <i>Physical Review E</i> 65,
051921, fig. 3, d'après un original de Franz Goller © 2002 The American Physical Society ; autorisation de reproduction
demandée à l'APS. Cette figure n'est pas couverte par la licence CC BY-NC-SA de ce document</small>.</i></p>

Le patch les traduit en paramètres physiques (pression, raideur et force des labres, ouverture du larynx et du bec) et
synthétise le son. C'est le même modèle que celui qui a servi, porté en Lisp, à juger l'agent pendant la GP.

<p align="center">
  <img src="../img/syrinx.png" alt="Capture d'écran du patch Pure Data syrinx-laje2002-affichage25.pd : commandes musculaires manuelles, générateur de gestes, paramètres du modèle, oscilloscope et sous-patchs" width="100%">
</p>
<p align="center"><i>Le patch <code>syrinx-laje2002-affichage25.pd</code> : à gauche les activités musculaires et leur
graphe (<code>muscles-vue</code>), au centre le générateur de gestes de Laje (2002), à droite les paramètres du modèle
calculés en direct ; en bas les sous-patchs, dont <code>[pd controle-OSC]</code>, qui pilote l'agent (chant, saut,
boucle, vitesse, trame injectée) et son « mode agent ».</i></p>

Le sous-patch `[pd controle-OSC]` règle l'agent en direct : choix du chant, saut à une trame, reprise en boucle, période
des trames, injection d'une trame. Son « mode agent » met le syrinx à l'écoute de neuromuse (source 1) et arrête le
calcul de ce que l'agent n'utilise pas (bronche droite, analyses auditives), ce qui réduit la synthèse d'environ 40 %. La variante `-affichage25` ne rafraîchit ses affichages que 25 fois par seconde : c'est l'interface graphique
de Pd, et non la synthèse, qui prenait l'essentiel du processeur. Le patch n'est pas publié pour l'instant.

## To deep or not to deep ?

La question s'est posée de savoir si cette architecture obtenue relève du "deep-learning". La réponse est oui, mais
**pas au sens strict** : l'agent a bien une profondeur.

**Ce qui l'en rapproche :**
- Des gestes d'entrée aux gestes prédits, le signal traverse quatre réseaux, soit **8 couches de poids et 4 couches cachées
  non linéaires**. C'est au-delà du seuil d'environ 3 que mentionne Schmidhuber (2015) pour parler de deep learning, avec sa
  « profondeur du chemin d'assignation de crédit ».
- La GP joue le rôle de la **recherche d'architecture neuronale (*neural architecture search*)** ou de la neuroévolution.
- **La récurrence** (le `rmlp`, à la Elman) et un **codage distribué du temps** (avec les bosses d'horloge).
- **Des poids transmis et affinés de génération en génération** constituent une forme d'apprentissage par transfert.

**Ce qui l'en distingue :**
- **Pas d'apprentissage de bout en bout.** Dans une `chaine`, chaque réseau est appris séparément, par
  rétropropagation, pour sa propre cible : les vrais gestes suivants. Le second apprend à corriger les prédictions déjà
  figées du premier. Aucune erreur ne traverse la chaîne : le premier réseau ne reçoit jamais le signal d'erreur de la
  sortie finale. C'est une **cascade de corrections**, proche du *stacked generalization* (Wolpert 1992) ou du
  boosting, pas un réseau profond appris d'un seul tenant.
- **Ni de représentations intermédiaires apprises.** Entre deux réseaux ne passent que 5 nombres, une prédiction de
  gestes contrainte à ressembler aux vrais gestes. Le deep learning apprend au contraire des représentations
  intermédiaires libres, de plus en plus abstraites.
- **La taille** : environ 2 700 poids, 13 à 19 neurones cachés par réseau.
- **Les briques sont classiques** : perceptrons multicouches à sigmoïde logistique, réseau d'Elman, rétropropagation pas à
  pas, sans normalisation, connexions résiduelles ni attention.

**En résumé :** il s'agit d'une architecture **profonde par sa structure**, trouvée par neuroévolution et héritée à la manière de
Lamarck, mais **apprise étage par étage**. C'est donc plutôt une *cascade évoluée de réseaux peu profonds*.

**Pour en faire du deep-learning**, il reste à :
1. apprendre la chaîne de bout en bout, l'erreur finale remontant à travers tous les réseaux ;
2. laisser passer entre les réseaux une couche cachée libre plutôt qu'une prédiction de gestes ;
3. utiliser une brique de deep learning : neuromuse a une classe `transformer` (Vaswani et al. 2017 : décodeur,
   attention multi-têtes, normalisation de couche, connexions résiduelles), qui peut entrer dans la grammaire de la GP.

> **Note : le GPU ne sert à rien ici.** Tout le calcul se fait sur le processeur, dans SBCL : la GP, l'apprentissage
> des réseaux, le modèle de syrinx et l'analyse des sons. Les réseaux sont minuscules (quelques milliers de poids) et
> appris un exemple à la fois, si bien que les transferts vers une carte graphique coûteraient plus que le calcul
> lui-même. Les essais faits sur la machine `frog` (GTX 950M) l'ont montré : à la taille réelle des réseaux de
> neuromuse, le code en listes est environ 40 fois plus rapide que le calcul matriciel par BLAS (`mgl-mat`), et la voie
> CUDA n'a de toute façon pas pu être utilisée depuis Lisp sur cette carte. Ce qui compte, c'est le
> nombre de cœurs (les évaluations de la GP se répartissent sur plusieurs fils) et leur fréquence. Un transformer ou des
> réseaux beaucoup plus grands changeraient la donne ; pas les agents décrits ici.

## Hypothèse en cours : des rmlp à deux ou trois couches cachées

Une autre voie vers la profondeur, plus proche du deep learning que la `chaine`, est de rendre **chaque réseau**
plus profond : un `rmlp` à deux ou trois couches cachées, appris de bout en bout par rétropropagation. Entre ses
couches passe alors une représentation **libre**, façonnée par l'erreur de sortie, et non une prédiction de gestes
imposée.

Un `rmlp` réinjecte l'activation d'une couche cachée dans ses entrées au pas suivant (c'est sa mémoire). Avec plusieurs
couches, on peut choisir laquelle :
- **la première** : la mémoire garde des traits proches de l'entrée (le geste, l'instant) ;
- **la dernière** : elle garde des traits plus abstraits, plus proches de « où en suis-je dans le chant » ;
- **plusieurs à la fois** : leurs activations sont mises bout à bout. `src/mlp.lisp` accepte désormais pour cela une
  liste de couches dans `recurrent-layer`.

**Premier test** (décembre 2026), hors GP, dans l'expérience la plus exigeante pour la mémoire : l'agent ne reçoit
plus l'identité du chant, seulement les 10 premières trames du vrai chant comme amorce, et doit continuer seul. Avec
200 époques et 3 graines par réseau :

| Réseau | Fitness par le son : moyenne (min–max) |
|---|---|
| 1 couche de 16 | 0,541 (0,492–0,603) |
| 1 couche de 24 | 0,539 (0,498–0,571) |
| 2 couches de 12, mémoire sur la 1re | 0,533 (0,461–0,599) |
| 2 couches de 12, mémoire sur la 2e | 0,528 (0,475–0,614) |
| 2 couches de 12, mémoire sur les deux | **0,495** (0,428–0,554) |

**Ce qu'on en tire, provisoirement :**
- d'une graine à l'autre, un même réseau varie davantage (0,10 à 0,14) que les réseaux entre eux (0,05 sur les
  moyennes) : avec 3 graines, aucune différence n'est établie ;
- la variante qui réinjecte les deux couches est la seule qui ressorte un peu. C'est une piste à confirmer sur une
  dizaine de graines ;
- à nombre d'époques égal, deux couches apprennent un peu moins bien qu'une : avec la sigmoïde logistique et une
  rétropropagation simple, le gradient s'atténue d'une couche à l'autre ;
- la profondeur ne donne pas, à elle seule, de mémoire à long terme. Un `rmlp` apprend un pas à la fois, sans
  rétropropagation dans le temps : rien ne lui apprend à garder l'amorce pendant 140 trames.

**L'hypothèse à tester** : une feuille `rmlp` à deux ou trois couches dans la grammaire de la GP, avec les deux couches
réinjectées, donnerait des agents plus profonds *et* appris de bout en bout à l'intérieur de chaque réseau. On
obtiendrait alors un deep learning modeste mais réel au sein de chaque étage, que la `chaine` pourrait toujours
composer. Trois couches n'ont pas encore été essayées. Pour une mémoire à long terme, il faudrait en plus une
rétropropagation dans le temps (tronquée), ou l'attention du `transformer`.

## Essai : le transformer dans la grammaire de la GP (décembre 2026)

La feuille `transformer` (2 à 4 têtes, dk = 8, fenêtre de 8 à 32 trames, une couche) a été ajoutée à la grammaire,
puis l'expérience sans identité (amorce de 10 trames) a été refaite : 4 évolutions de 15 générations, 2 en Lamarck et
2 en Baldwin, menées en parallèle : environ 30 heures de calcul en tout, 12 h 30 du début à la fin. Chaque meilleur agent est ensuite réentraîné de zéro sur 5 graines ; la
note est la moyenne de ces 5 fidélités (plus bas = mieux), comparée aux mêmes évolutions sans transformer :

| Essai | Agent final (le meilleur de l'évolution, réentraîné) | Avec transformer | Sans transformer |
|---|---|---|---|
| Lamarck 1 | `(horloge 16 (horloge 28 (mlp 14)))` | 0,513 | 0,528 |
| Lamarck 2 | `(horloge 28 (horloge 30 (rmlp 12)))` | 0,509 | **0,484** |
| Baldwin 1 | `(horloge 28 (chaine (mlp 18) (chaine (rmlp 17) (mlp 7))))` | **0,463** (0,434–0,480) | 0,519 |
| Baldwin 2 | `(chaine (horloge 13 (chaine (horloge 28 (mlp 12)) (transformer 3 8 21 1))) (horloge 26 (rmlp 14)))` | 0,503 (0,439–0,591) | 0,528 |

- **Le meilleur agent des huit évolutions (0,463) n'a pas de transformer** : une horloge qui pilote une chaîne de
  trois petits réseaux.
- **Un seul agent final garde un transformer** (Baldwin 2, 3 têtes, fenêtre de 21 trames, au milieu d'une chaîne),
  avec une note moyenne et très variable d'une graine à l'autre (0,44 à 0,59).
- En moyenne, les évolutions avec transformer font un peu mieux (0,497 contre 0,515), mais avec deux évolutions par
  mode, l'écart reste dans le bruit, et le gain le plus net vient d'un agent qui n'en contient pas.
- À ces tailles (un pinson, 4 chants, 200 époques par réseau neuf), l'évolution préfère presque toujours de petits
  `mlp` et `rmlp` sous des horloges : le transformer coûte 3 à 9 fois plus de calcul qu'un `rmlp` pour ce qu'il
  apporte.

## Proposition : une architecture sans GP

Les essais désignent ce qui compte : une **horloge** (toutes les évolutions l'ont gardée), de **petits réseaux**
récurrents, et une façon de savoir **quel chant** continuer. C'est ce dernier point qui manque aux agents sans
identité : ils doivent le deviner à partir des 10 trames de l'amorce, et rien dans leur apprentissage, pas à pas, ne
le leur apprend. La proposition qui suit, à tester, compose à la main les classes de neuromuse en donnant à chacune le
rôle où elle est la plus forte.

```
 amorce (10 trames) ──► transformer « reconnaisseur » ──► contexte c (4 valeurs, figé après l'amorce)
                                                                  │
 horloge (28 bosses sur 133 trames) ──────────────────────────────┤
                                                                  ▼
 gestes(t) ─────────────────────────────────────► rmlp « chanteur », 2 couches cachées (12, 12), les deux réinjectées
                                                                  │
                                                                  ▼
                                                     auto-assoc « garde-fou » ──► gestes(t+1) ──► syrinx
```

1. **L'horloge** : les 28 bosses gaussiennes d'`horloge`, réparties sur la longueur moyenne du chant (133 trames).
   Elle donne au chanteur sa position dans le chant, ce qu'un réseau appris pas à pas ne sait pas mesurer seul.
2. **Le reconnaisseur : un `transformer`** (2 têtes, dk = 8, une couche), dont la **fenêtre est exactement l'amorce**
   (10 trames). C'est là que l'attention sert vraiment : elle compare entre elles toutes les trames de l'amorce, alors
   que dans les agents de la GP, la fenêtre (8 à 32 trames) glissait le long d'un chant de 133 trames et perdait
   l'amorce de vue. Il est appris, en supervisé, à rendre pour chaque amorce la probabilité de chacun des 4 chants
   (`out-size` 4) : l'identité est connue pendant l'apprentissage, jamais pendant le jeu. Sa sortie, calculée une
   fois à la fin de l'amorce, devient un contexte c constant pour tout le reste du chant. Alternative plus légère à
   comparer : une `som` (contre-propagation), où la suite des gagnants de l'amorce désigne le chant.
3. **Le chanteur : un `rmlp` à deux couches cachées de 12**, les deux réinjectées (la variante la meilleure du test
   hors GP, 0,495). Entrées : gestes(t), horloge(t) et c ; sortie : gestes(t+1). C'est l'ancien agent *avec* identité,
   à ceci près que l'identité est maintenant déduite de l'amorce. Pour l'habituer à ses propres erreurs, qui
   s'accumulent quand il chante seul, on peut bruiter ses entrées pendant l'apprentissage.
4. **Le garde-fou : un `auto-assoc`** appris sur les vraies trames de gestes. À chaque pas, la prédiction lui est
   présentée et c'est sa reconstruction (`run-auto-assoc`) qui part vers le syrinx : comme dans *L'Écarlate* (2001),
   il ramène une trame vers les situations apprises, ce qui devrait limiter la dérive. La distance entre la
   prédiction et sa reconstruction donne en plus un signal de confiance, utilisable en concert.

**Ce que l'on peut en attendre**, sans garantie : les agents de la GP *avec* identité obtenaient environ 0,43 en
moyenne sur deux des quatre essais (mesure sur le chant entier, donc pas strictement comparable), ceux *sans*
identité 0,46 à 0,53. Si le reconnaisseur retrouve le bon chant à partir de l'amorce, le chanteur se retrouve dans le
cas avec identité, et la proposition devrait passer sous le meilleur agent sans identité (0,463). Le test à faire :
d'abord le taux de reconnaissance du transformer seul (4 chants, amorces bruitées), puis la fidélité de l'ensemble,
sur 10 graines, contre `(horloge 28 (chaine (mlp 18) (chaine (rmlp 17) (mlp 7))))`.

**Ce qui reste hors de portée** : aucune pièce n'est apprise de bout en bout avec les autres, et il n'y a pas de
rétropropagation dans le temps. La mémoire à long terme vient de l'horloge et du contexte c, pas de l'apprentissage.

## Références

- Chen, T., Goodfellow, I. & Shlens, J. (2016). Net2Net: Accelerating learning via knowledge transfer. *International
  Conference on Learning Representations (ICLR)*.
- Elman, J. L. (1990). Finding structure in time. *Cognitive Science*, 14(2), 179–211.
- Hinton, G. E. & Nowlan, S. J. (1987). How learning can guide evolution. *Complex Systems*, 1, 495–502.
- Koza, J. R. (1992). *Genetic Programming: On the Programming of Computers by Means of Natural Selection*. MIT Press.
- Laje, R., Gardner, T. J. & Mindlin, G. B. (2002). Neuromuscular control of vocalizations in birdsong: A model.
  *Physical Review E*, 65, 051921. https://doi.org/10.1103/PhysRevE.65.051921
- Montana, D. J. (1995). Strongly typed genetic programming. *Evolutionary Computation*, 3(2), 199–230.
- Schmidhuber, J. (2015). Deep learning in neural networks: An overview. *Neural Networks*, 61, 85–117.
- Vaswani, A., Shazeer, N., Parmar, N., Uszkoreit, J., Jones, L., Gomez, A. N., Kaiser, Ł. & Polosukhin, I. (2017).
  Attention is all you need. *Advances in Neural Information Processing Systems*, 30.
- Voisin, F. *refrains* : morphologie et similarité de séquences (classification, distance d'édition, entropie).
  https://github.com/FredVoisin/refrains
- Wolpert, D. H. (1992). Stacked generalization. *Neural Networks*, 5(2), 241–259.

---

*Ce document et ses images sont sous licence [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/), Frédéric Voisin, 2026.*
