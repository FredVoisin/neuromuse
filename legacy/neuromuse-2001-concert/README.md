# neuromuse — version du concert *L'Écarlate* (2001)

**Archive historique, non maintenue.** Ces fichiers sont conservés tels
quels, comme référence. Ils ne sont pas destinés à être corrigés ni
chargés avec la version actuelle de neuromuse.

Le fichier `ANN1.4.lisp` est le code qui a donné naissance par la suite
au projet Lisp neuromuse. Il est lui-même issu d'une version antérieure,
datée de mars 1999 (voir `../neuromuse-1999-03/`, à venir).

## Contexte

Cette version de neuromuse est celle qui a été utilisée pour
*L'Écarlate*, de Kasper T. Toeplitz et Myriam Gourfink, créée le
7 juin 2001 à l'Ircam (Espace de projection, Paris), dans le cadre du
festival Agora.

Rôle de neuromuse dans l'œuvre : deux réseaux de neurones, sur le
PowerBook G3 de Fred Voisin, qui jouait sur scène avec le MLP récurrent
pendant que Laurence Marthouret notait la danse en direct sur
l'interface de LabanOnLisp (LOL), sur un autre ordinateur. Les deux
machines étaient reliées en MIDI (MidiShare), et le PowerBook aux
synthétiseurs.

- **`ecarl180`, une mémoire auto-associative de 180 cellules**, écoutait
  la danse. LabanOnLisp envoyait, pour chaque moment de danse, les
  mesures de la notation de Laban (angle, vitesse, durée, amplitude,
  écart, appui) ; `get-moment` (`getmidi.lisp`) en faisait un vecteur de
  180 valeurs (10 instants × 18 dimensions). Le réseau, entraîné avant le
  concert sur des *situations* de la chorégraphie de Myriam Gourfink,
  n'était que joué pendant la pièce : la distance entre chaque moment et
  sa reconstruction (`*distances*`) disait à quel point la danse
  s'écartait des situations apprises. Voir
  [doc/auto-assoc-exemples.md](../../doc/auto-assoc-exemples.md),
  section 4.
- **`sin1C`, un MLP récurrent** (classe `MLPJ` : 4 entrées, couches
  cachées de 10, 10, 8 et 8 cellules, 3 sorties ; la dernière couche
  cachée réinjectée en entrée), menait le son. Ses entrées venaient de la
  danse, plus la couche récurrente. À chaque pas, ses trois sorties
  donnaient la fréquence, l'amplitude du signal audio (lue dans la table
  des écarts de la danse, envoyée sur 74 contrôleurs) et la durée du pas
  suivant, de 1 à 20 secondes ; la pièce s'arrêtait après 1200 secondes.
  Dans les scripts du concert (`run-ecsin*.lisp`), le réseau est joué en
  boucle sur ses sorties précédentes, et la danse agit par la table des
  écarts et par une température (`*TEMP*`), un bruit ajouté à la mémoire
  du réseau : dans `run-ecsin2.lisp`, ce bruit est réglé par les
  distances d'`ecarl180`, sur un second réseau, `sin2C`.
  `run-ecsinII.lisp` fait tourner 74 réseaux semblables, un par sinus ;
  seul `sin1C` a été sauvegardé. Voir
  [doc/MLP-exemples.md](../../doc/MLP-exemples.md), section 4, et
  `examples/ecarlate-sin1c.lisp`, qui rejoue `sin1C` aujourd'hui.

Fiche du concert :
https://ressources.ircam.fr/fr/media/x218df0_lecarlate-myriam-gourfink-kasper-t-toeplit

## Environnement d'origine

- Macintosh Common Lisp, Mac OS 9
- PowerBook G3 « Pismo » (PowerPC) de Fred Voisin
- Communication en temps réel via MIDI (MidiShare) avec la scène et avec
  l'ordinateur dédié à l'analyse de la danse, qui faisait tourner Laban
  on Lisp : https://github.com/FredVoisin/LabanOnLisp

## Contenu

Chargement et interface
- ` ECARLATE-loader.lisp` : loader de l'ensemble (l'espace initiale le
  plaçait en tête dans le Finder)
- `Ecarlate-menu.lisp` : menu MCL propre au concert
- `gel-control.lisp`, `Resin-control.lisp` : interfaces graphiques en
  Lisp, ajoutées au menu, pour d'autres contrôles pendant le concert

Réseaux de neurones
- `ANN 1.4.lisp` : bibliothèque de réseaux de neurones, noyau du futur
  neuromuse
- `ANN 1.4-old.pfsl` : version compilée antérieure de la bibliothèque
- `annthermometer.pfsl` : affichage du taux d'erreur en temps réel et
  contrôle de la température du réseau (compilé) ; ancêtre de
  `neurOM-thermometer` dans la version OpenMusic de 2003
- `ecarl180-1.lisp`, `ecarl180-1.net@3584-2805` : sauvegardes
  d'instances du réseau `ecarl180` ; `@3584-2805` indique les numéros
  d'epochs d'apprentissage
- `sin1C` : sauvegarde de l'instance du réseau `sin1C`, un MLP récurrent
  à la Jordan
- `Temp.lisp` : commandes Lisp pour afficher la courbe d'apprentissage

Temps réel et MIDI
- `MidiShare.pfsl` : interface MidiShare pour MCL, compilée
- `getmidi.lisp`, `MIDI&PROC.lisp` : contrôle en MIDI via MidiShare
- `chrono.lisp` 

Exécution pendant le concert
- `run-ecsin.lisp`, `run-ecsinII.lisp`, `run-ecsin2.lisp` : variantes
  d'expressions prêtes à être évaluées pendant le concert

Les fichiers `.pfsl` sont des fichiers compilés (fasl) pour MCL sur
PowerPC.

## Notes de conservation

- Fichiers en fins de ligne CR (Mac classique) ; pour les lire sur un
  système actuel :
  `tr '\r' '\n' < fichier | iconv -f MACINTOSH -t UTF-8`
- Les dates de modification d'origine des fichiers ont été perdues lors
  de copies successives. La date du commit correspond à celle du concert.
