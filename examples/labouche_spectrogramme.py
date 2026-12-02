"""Le spectrogramme de labouche16k.wav pour l'apprentissage, comme le 4 oct. 2026
(chaine reconstituee et verifiee le 2 dec. 2026, voir examples/labouche.md) :

  python3 examples/labouche_spectrogramme.py chemin/labouche16k.wav [dossier]

1. sox dessine le spectrogramme mono (les deux canaux melanges), 100 trames/s,
   129 bandes (FFT 256 points a 16 kHz : 0 a 8000 Hz par pas de 62,5 Hz),
   monochrome, sans axes (sox ... spectrogram -X 100 -y 129 -m -r) ;
2. chaque colonne de l'image est une trame, lue du grave a l'aigu, niveau de
   gris / 255 : labouche16k.csv (129 valeurs par ligne) ;
3. sans la bande 0 Hz : labouche128.csv (128 valeurs) ;
4. sans la bande 62,5 Hz, separees par des espaces : labouche.txt (127 valeurs,
   pour pd/fft2osc.pd) ;
5. la meme chose entre parentheses, sous l'en-tete ci-dessous (provenance,
   *LABOUCHE-FREQS*, *LABOUCHE-DT*) : labouche_vecteurs.lisp, le fichier
   d'apprentissage.

Ces fichiers (27 Mo chacun) ne sont pas dans le depot : ce script les refait.

Bibliotheque standard de Python seulement (le PNG est decode avec zlib)."""
import os, struct, subprocess, sys, tempfile, zlib

ENTETE_LISP = ''';;; labouche -- spectrogramme de labouche16k.wav pour l'apprentissage (SOM, etc.)
;;;
;;; Provenance (4 oct. 2026 ; reconstituee et verifiee le 2 dec. 2026, voir
;;; examples/labouche.md) :
;;;  1. labouche.wav (48 kHz, 24 bits, stereo, 302,77 s) reechantillonne en
;;;     labouche16k.wav (16 kHz, 16 bits, stereo) : sox labouche.wav -b 16 -r 16000
;;;     labouche16k.wav redonne ce fichier a 1 pas de quantification pres ;
;;;  2. spectrogramme de sox, mono (les deux canaux melanges), 100 trames/s,
;;;     129 bandes (FFT 256 points : 0 a 8000 Hz par pas de 62,5 Hz), monochrome,
;;;     sans axes :
;;;       sox labouche16k.wav -n remix - spectrogram -X 100 -y 129 -m -r -o labouche.png
;;;  3. chaque colonne de l'image (une trame) lue du grave a l'aigu, niveau de
;;;     gris / 255 : labouche16k.csv (129 valeurs) -- reproduit a l'identique,
;;;     30277 trames sur 30277 ;
;;;  4. sans la bande 0 Hz : labouche128.csv (128 valeurs, 62,5 a 8000 Hz) ;
;;;  5. sans la bande 62,5 Hz, en espaces : labouche.txt (127 valeurs, pour
;;;     pd/fft2osc.pd), puis entre parentheses : ce fichier.
;;;
;;; 30277 trames de 10 ms (302,77 s) ; 127 bandes de 125 a 8000 Hz par pas de
;;; 62,5 Hz (*LABOUCHE-FREQS*, la frequence de chaque valeur d'une trame).
;;; Intensite 0..1 : le niveau de gris du spectrogramme de sox, qui couvre par
;;; defaut 120 dB (0 vers -120 dB, 1 vers 0 dB, plein niveau).
;;;
;;; Corrige le 2 dec. 2026 : l'en-tete d'origine etait celui de
;;; pinson_vecteurs.lisp (18 bandes de 344,53 Hz, 6783 trames de 2,064 ms),
;;; et *LABOUCHE-FREQS* commencait a 62,5 Hz (128 frequences pour 127 valeurs :
;;; chaque valeur etait attribuee a la bande voisine).

(defparameter *labouche-freqs*
 '(125.0 187.5 250.0 312.5 375.0 437.5 500.0 562.5 625.0 687.5 750.0 812.5 875.0 937.5 1000.0 1062.5
   1125.0 1187.5 1250.0 1312.5 1375.0 1437.5 1500.0 1562.5 1625.0 1687.5 1750.0 1812.5 1875.0 1937.5
   2000.0 2062.5 2125.0 2187.5 2250.0 2312.5 2375.0 2437.5 2500.0 2562.5 2625.0 2687.5 2750.0 2812.5
   2875.0 2937.5 3000.0 3062.5 3125.0 3187.5 3250.0 3312.5 3375.0 3437.5 3500.0 3562.5 3625.0 3687.5
   3750.0 3812.5 3875.0 3937.5 4000.0 4062.5 4125.0 4187.5 4250.0 4312.5 4375.0 4437.5 4500.0 4562.5
   4625.0 4687.5 4750.0 4812.5 4875.0 4937.5 5000.0 5062.5 5125.0 5187.5 5250.0 5312.5 5375.0 5437.5
   5500.0 5562.5 5625.0 5687.5 5750.0 5812.5 5875.0 5937.5 6000.0 6062.5 6125.0 6187.5 6250.0 6312.5
   6375.0 6437.5 6500.0 6562.5 6625.0 6687.5 6750.0 6812.5 6875.0 6937.5 7000.0 7062.5 7125.0 7187.5
   7250.0 7312.5 7375.0 7437.5 7500.0 7562.5 7625.0 7687.5 7750.0 7812.5 7875.0 7937.5 8000.0)
  "Frequence (Hz) de chacune des 127 valeurs d'une trame.")

(defparameter *labouche-dt* 0.01 "duree d'une trame en secondes (100 trames/s)")

'''


def lire_png(chemin):
    """(largeur, hauteur, lignes de pixels en niveaux de gris 0..255)."""
    d = open(chemin, "rb").read()
    assert d[:8] == b"\x89PNG\r\n\x1a\n"
    i, idat, palette = 8, b"", None
    while i < len(d):
        n = struct.unpack(">I", d[i:i + 4])[0]
        t, c = d[i + 4:i + 8], d[i + 8:i + 8 + n]
        i += 12 + n
        if t == b"IHDR":
            w, h, prof, coul = struct.unpack(">IIBB", c[:10])
        elif t == b"PLTE":
            palette = [c[k] for k in range(0, len(c), 3)]   # gris : R = V = B
        elif t == b"IDAT":
            idat += c
    assert prof == 8 and coul in (0, 3), "PNG 8 bits gris ou palette attendu"
    brut, lignes, prec, k = zlib.decompress(idat), [], bytearray(w), 0
    for _ in range(h):
        f, cur = brut[k], bytearray(brut[k + 1:k + 1 + w])
        k += 1 + w
        for x in range(w):
            a = cur[x - 1] if x else 0
            b = prec[x]
            c = prec[x - 1] if x else 0
            if f == 1:
                cur[x] = (cur[x] + a) & 255
            elif f == 2:
                cur[x] = (cur[x] + b) & 255
            elif f == 3:
                cur[x] = (cur[x] + (a + b) // 2) & 255
            elif f == 4:
                p = a + b - c
                pa, pb, pc = abs(p - a), abs(p - b), abs(p - c)
                cur[x] = (cur[x] + (a if pa <= pb and pa <= pc else b if pb <= pc else c)) & 255
        lignes.append(bytes(palette[v] for v in cur) if palette else bytes(cur))
        prec = cur
    return w, h, lignes


def main(wav, dossier="."):
    with tempfile.TemporaryDirectory() as tmp:
        png = os.path.join(tmp, "labouche.png")
        subprocess.run(["sox", wav, "-n", "remix", "-", "spectrogram",
                        "-X", "100", "-y", "129", "-m", "-r", "-o", png], check=True)
        w, h, lignes = lire_png(png)
    assert h == 129, h
    trames = [[lignes[h - 1 - y][t] / 255 for y in range(h)] for t in range(w)]  # grave -> aigu
    fmt = lambda v: f"{v:.4f}"
    with open(os.path.join(dossier, "labouche16k.csv"), "w") as o:
        o.writelines(",".join(map(fmt, tr)) + "\n" for tr in trames)
    with open(os.path.join(dossier, "labouche128.csv"), "w") as o:
        o.writelines(",".join(map(fmt, tr[1:])) + "\n" for tr in trames)
    with open(os.path.join(dossier, "labouche.txt"), "w") as o:
        o.writelines(" ".join(map(fmt, tr[2:])) + "\n" for tr in trames)
    with open(os.path.join(dossier, "labouche_vecteurs.lisp"), "w") as o:
        o.write(ENTETE_LISP + "(defparameter *labouche-fft* '(\n")
        o.writelines("(" + " ".join(map(fmt, tr[2:])) + ")\n" for tr in trames)
        o.write(")\n)\n")
    print(f"{w} trames de 10 ms ; {h} bandes de 0 a 8000 Hz")


if __name__ == "__main__":
    main(*sys.argv[1:])
