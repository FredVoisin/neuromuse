# labouche : le spectrogramme qui sert à l'apprentissage

*Données préparées le 4 octobre 2026 ; chaîne reconstituée, vérifiée et documentée le 2 décembre 2026.*

`labouche_vecteurs.lisp` est le spectrogramme de l'enregistrement `labouche` : une suite de **30 277 trames de 10 ms**
(302,77 s), chacune de **127 valeurs entre 0 et 1**, une par bande de fréquence de **125 à 8 000 Hz** par pas de
62,5 Hz. C'est ce fichier qui sert à l'apprentissage, par exemple d'une SOM.

**Ni l'enregistrement ni ces fichiers de données ne sont dans le dépôt** : `labouche_vecteurs.lisp`, `labouche.txt` et
les deux CSV font environ 27 Mo chacun. Ce document explique comment ils ont été obtenus, et
`labouche_spectrogramme.py` les refait à l'identique à partir de `labouche16k.wav`.

`labouche_som.lisp` (une SOM 12 × 12) charge `labouche_vecteurs.lisp` : il faut donc d'abord le refaire avec le script.
Ce fichier a été dans le dépôt du 2 décembre 2026 (commit `ced6149`, version d'origine avec les fréquences décalées)
jusqu'à son retrait le même jour.

## La chaîne de fabrication

| Étape | Fichier | Contenu |
|---|---|---|
| 0 | `labouche.wav` (hors dépôt) | l'enregistrement : 48 kHz, 24 bits, stéréo, 302,77 s |
| 1 | `labouche16k.wav` (hors dépôt) | rééchantillonné à 16 kHz, 16 bits, stéréo |
| 2 | (image intermédiaire) | spectrogramme de sox : mono, 100 trames/s, 129 bandes, niveaux de gris |
| 3 | `labouche16k.csv` | une ligne par trame : 129 valeurs, de 0 à 8 000 Hz |
| 4 | `labouche128.csv` | la même, sans la bande 0 Hz : 128 valeurs, de 62,5 à 8 000 Hz |
| 5 | `labouche.txt` | sans la bande 62,5 Hz, séparé par des espaces : 127 valeurs, de 125 à 8 000 Hz |
| 6 | `labouche_vecteurs.lisp` | `labouche.txt` entre parenthèses, avec `*labouche-freqs*` et `*labouche-dt*` |

**1. Rééchantillonnage.** `sox labouche.wav -b 16 -r 16000 labouche16k.wav` redonne `labouche16k.wav` à un pas de
quantification près. Il ne diffère que d'au plus 1 sur 65 536, à cause du bruit de quantification ou du réglage du
rééchantillonneur.

**2. Spectrogramme.** sox mélange les deux canaux en un seul, puis dessine le spectrogramme :

```
sox labouche16k.wav -n remix - spectrogram -X 100 -y 129 -m -r -o labouche.png
```

- `remix -` : mono, les deux canaux mélangés (sans cela, sox dessine un canal au-dessus de l'autre) ;
- `-X 100` : 100 colonnes par seconde, donc une trame toutes les 10 ms ;
- `-y 129` : 129 lignes, soit une FFT de 256 points à 16 kHz, de 0 à 8 000 Hz par pas de 62,5 Hz ;
- `-m` : monochrome ; `-r` : l'image brute, sans axes ni légende.

sox couvre par défaut une plage de 120 dB. Un pixel noir correspond à −120 dB ou moins, un pixel blanc au plein niveau.

**3. De l'image aux nombres.** Chaque colonne de l'image est une trame, lue du bas (grave) vers le haut (aigu). Chaque
valeur est le niveau de gris du pixel divisé par 255, écrit avec 4 décimales. Toutes les valeurs des fichiers sont
donc des multiples de 1/255.

**4 et 5.** Les deux bandes les plus graves (0 et 62,5 Hz) sont retirées l'une après l'autre.

**6.** `labouche.txt` est mis entre parenthèses, une trame par ligne, sous l'en-tête de `labouche_vecteurs.lisp`.

## Refaire la chaîne

`labouche_spectrogramme.py` refait les étapes 2 à 6 à partir de `labouche16k.wav`, et écrit les quatre fichiers
`labouche16k.csv`, `labouche128.csv`, `labouche.txt` et `labouche_vecteurs.lisp`, ce dernier avec son en-tête (provenance,
`*labouche-freqs*`, `*labouche-dt*`). Il n'utilise que sox et la bibliothèque standard de Python :

```
python3 examples/labouche_spectrogramme.py chemin/labouche16k.wav [dossier]
```

**Vérifié le 2 décembre 2026** : il redonne les quatre fichiers à l'identique, octet pour octet, soit 30 277 trames sur
30 277. La commande sox ci-dessus est donc bien celle qui a servi le 4 octobre.

## Ce qui a été corrigé dans `labouche_vecteurs.lisp` (et que le script écrit)

L'en-tête d'origine était celui de `pinson_vecteurs.lisp`, à peine modifié. Il annonçait 18 bandes de 344,53 Hz et
6 783 trames de 2,064 ms. Il en résultait deux erreurs, corrigées le 2 décembre 2026 :

- **décalage d'une bande** : `*labouche-freqs*` comptait 128 fréquences, de 62,5 à 8 000 Hz, alors qu'une trame n'a
  que 127 valeurs, de 125 à 8 000 Hz. Chaque valeur était donc attribuée à la bande voisine, plus grave de 62,5 Hz. La
  liste commence maintenant à 125 Hz ;
- **durée d'une trame** : `*labouche-dt*` valait 0,002064 s au lieu de **0,01 s**.

Les données elles-mêmes (`*labouche-fft*`) n'ont pas changé.

## Écouter : `pd/fft2osc.pd`

`pd/fft2osc.pd` resynthétise le spectrogramme avec 128 oscillateurs, en lisant `labouche.txt`. Chaque oscillateur est
une instance de l'abstraction `pd/voix.pd` (`clone voix 128`). Elle joue le bin k à la fréquence k × fbase, avec
l'amplitude 10^((v − 1) × 6) : une valeur v de 0 à 1 correspond à −120 à 0 dBFS, la plage de sox.

- **Fréquence d'analyse** : réglée à **16 000 Hz** au chargement (elle était à 44 100), soit fbase = 16 000 / 256 =
  62,5 Hz, le pas des bandes de `labouche.txt`.
- **Chemin** : le patch lit `labouche.txt` à un chemin absolu, `/Users/fred/projets/neuromusedoc/labouche.txt`, laissé
  tel quel. Adapte-le à l'endroit où se trouve le fichier (depuis `examples/pd/`, ce serait `../labouche.txt`).
- **Bins** : la première valeur d'une ligne de `labouche.txt` correspond à 125 Hz, c'est-à-dire au bin 2 (2 × 62,5).
  Le patch crée donc 127 voix numérotées de 2 à 128 (`clone -s 2 voix 127`), et la voix k lit la valeur d'indice
  k − 2 (`voix.pd`). Chaque bande est ainsi jouée à sa fréquence, de 125 à 8 000 Hz. Avant cette correction
  (2 décembre 2026), le patch créait 128 voix de 1 à 128, qui lisaient l'indice k − 1 : chaque bande était jouée
  62,5 Hz trop bas.

Ces corrections (fréquence d'analyse et bins) ne portent que sur les copies de `examples/pd/`. Les originaux de
`neuromusedoc/pd/` sont inchangés.
