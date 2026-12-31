"""rogner.py — retire les marges blanches du bas des captures et coupe la galerie en deux."""
import sys, glob, os
from PIL import Image, ImageChops
dossier = sys.argv[1] if len(sys.argv) > 1 else "../images"

def rogner_bas(im, seuil=245, marge=30):
    """Coupe sous la dernière ligne de contenu. Une ligne pleine largeur isolée
    (bordure de carte, 1 à 3 pixels) n'est pas du contenu ; un aplat coloré l'est."""
    g = im.convert("L")
    w, h = g.size
    px = g.load()
    xs = range(marge, w - marge, 3)
    def etat(y):
        n = sum(1 for x in xs if px[x, y] < seuil)
        return 0 if n == 0 else (2 if n >= 0.9 * len(xs) else 1)
    etats = [etat(y) for y in range(h)]
    bas = None
    for y in range(h - 1, -1, -1):
        if etats[y] == 1:
            bas = y; break
        if etats[y] == 2:
            run = 0
            while y - run >= 0 and etats[y - run] == 2:
                run += 1
            if run >= 5:
                bas = y; break
    if bas is None:
        return im
    return im.crop((0, 0, w, min(h, bas + 24)))

A_ROGNER = ["app-galerie-grille", "app-galerie-revelee", "app-repetitions-reference", "app-interpretation", "app-intro-tableau", "app-tests-hetero"]
for f in [os.path.join(dossier, n + ".png") for n in A_ROGNER if os.path.exists(os.path.join(dossier, n + ".png"))]:
    im = Image.open(f)
    im2 = rogner_bas(im)
    if im2.size != im.size:
        im2.save(f)

# Galerie : deux moitiés (nuages 1 à 8, 9 à 16), coupées entre deux rangées.
for nom in ["app-galerie-grille", "app-galerie-revelee"]:
    f = os.path.join(dossier, nom + ".png")
    if not os.path.exists(f):
        continue
    im = Image.open(f).convert("RGB")
    # coupe au milieu de la bande blanche (≥ 20 lignes) la plus proche du milieu
    px = im.load(); w, h = im.size
    blanc = [all(px[x, y] == (255, 255, 255) for x in range(40, w - 40, 5)) for y in range(h)]
    bandes, y = [], 0
    while y < h:
        if blanc[y]:
            d = y
            while y < h and blanc[y]:
                y += 1
            if y - d >= 20:
                bandes.append((d + y) // 2)
        y += 1
    coupe = min(bandes, key=lambda c: abs(c - h // 2)) if bandes else h // 2
    im.crop((0, 0, w, coupe)).save(os.path.join(dossier, nom + "-1.png"))
    im.crop((0, coupe, w, h)).save(os.path.join(dossier, nom + "-2.png"))
    print(nom, "coupée à", coupe, "sur", h)
