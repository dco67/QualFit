"""
captures.py — parcourt l'application QualFit avec Playwright, vérifie qu'aucune
erreur n'apparaît et produit les captures d'écran du manuel.

Usage : python3 captures.py URL DOSSIER_IMAGES [--test]
  --test : vérification seulement (pas d'écriture d'images définitives).

MathJax est servi depuis une copie locale (variable MATHJAX_DIR) lorsque le CDN
n'est pas joignable ; Google Fonts est bloqué (polices de repli).
"""
import os, re, sys, time
from playwright.sync_api import sync_playwright

URL = sys.argv[1] if len(sys.argv) > 1 else "http://127.0.0.1:7777"
OUT = sys.argv[2] if len(sys.argv) > 2 else "captures"
TEST = "--test" in sys.argv
MATHJAX_DIR = os.environ.get("MATHJAX_DIR", "/tmp/claude-0/src/mj/package")
os.makedirs(OUT, exist_ok=True)
erreurs = []


def attendre(page, extra=0.8):
    page.wait_for_timeout(400)
    page.wait_for_function("!document.documentElement.classList.contains('shiny-busy')", timeout=60000)
    page.wait_for_timeout(int(extra * 1000))


def onglet(page, nom, niveau="top"):
    if niveau == "top":
        page.locator(".navbar a.nav-link", has_text=nom).first.click()
    else:
        page.locator(".tab-pane.active a.nav-link", has_text=nom).first.click()
    attendre(page)


def curseur(page, ident, valeur):
    page.evaluate(f"var e = $('#{ident}'); e.data('ionRangeSlider').update({{from: {valeur}}}); e.trigger('change')")
    attendre(page, 0.6)
    v = page.evaluate(f"Shiny.shinyapp.$inputValues['{ident}']")
    if abs(float(v) - float(valeur)) > 1e-9:
        erreurs.append(f"curseur {ident} : {v} au lieu de {valeur}")


def nombre(page, ident, valeur):
    page.evaluate(f"$('#{ident}').val({valeur}).trigger('change')")
    attendre(page, 0.6)


def choisir(page, ident, valeur):
    page.evaluate(f"$('#{ident}')[0].selectize.setValue('{valeur}')")
    attendre(page, 1.5)


def cocher(page, ident, etat=True):
    page.evaluate(f"$('#{ident}').prop('checked', {str(etat).lower()}).trigger('change')")
    attendre(page, 0.6)


def radio(page, nom, valeur):
    page.evaluate(f"$('input[name={nom}][value={valeur}]').prop('checked', true).trigger('change')")
    attendre(page, 0.6)


def verifier(page, contexte):
    errs = page.locator(".shiny-output-error:visible").all_inner_texts()
    errs = [e for e in errs if e.strip()]
    if errs:
        erreurs.append(f"{contexte} : {errs}")


def capture(page, nom, selecteur=None, plein=False):
    chemin = os.path.join(OUT, nom + ".png")
    if selecteur and selecteur.startswith("#ui_"):
        # Sortie uiOutput : la boîte englobante est celle de ses enfants.
        page.locator(selecteur).first.scroll_into_view_if_needed()
        page.wait_for_timeout(300)
        r = page.evaluate("""(s) => { const e = document.querySelector(s);
            let x1=1e9, y1=1e9, x2=-1e9, y2=-1e9;
            for (const c of e.querySelectorAll(':scope > *')) { const b = c.getBoundingClientRect();
              if (b.width === 0) continue; x1=Math.min(x1,b.left); y1=Math.min(y1,b.top);
              x2=Math.max(x2,b.right); y2=Math.max(y2,b.bottom); }
            return {x: x1 - 8 + window.scrollX, y: y1 - 8 + window.scrollY, width: x2 - x1 + 16, height: y2 - y1 + 16}; }""", selecteur)
        page.screenshot(path=chemin, clip=r, full_page=True)
    elif selecteur:
        page.locator(selecteur).first.screenshot(path=chemin)
    else:
        page.screenshot(path=chemin, full_page=plein)
    print("capture", chemin)


def grand(page, h=2600):
    """Agrandit la fenêtre pour capturer un panneau entier, sans défilement interne."""
    page.set_viewport_size({"width": 1440, "height": h})
    attendre(page, 1.2)


def normal(page):
    page.set_viewport_size({"width": 1440, "height": 900})
    attendre(page, 0.8)


def reinitialiser(page):
    page.goto(URL)
    attendre(page, 2.5)


with sync_playwright() as p:
    nav = p.chromium.launch()
    page = nav.new_page(viewport={"width": 1440, "height": 900}, device_scale_factor=1.5)
    page.on("console", lambda m: erreurs.append("console : " + m.text) if m.type == "error" and "fonts.g" not in m.text and "ERR_FAILED" not in m.text else None)
    page.on("pageerror", lambda e: erreurs.append("pageerror : " + str(e)))
    page.route(re.compile(r"https://fonts\.(googleapis|gstatic)\.com/.*"), lambda r: r.abort())

    def servir_mathjax(route):
        url = route.request.url
        rel = re.sub(r"^https://[^/]+/(mathjax/)?(latest|[0-9.]+)/", "", url).split("?")[0]
        chemin = os.path.join(MATHJAX_DIR, rel)
        if os.path.exists(chemin):
            route.fulfill(path=chemin)
        else:
            route.abort()
    page.route(re.compile(r"https://(mathjax\.rstudio\.com|cdn\.jsdelivr\.net/npm/mathjax@[^/]+|cdnjs\.cloudflare\.com/ajax/libs/mathjax/[^/]+)/.*"), servir_mathjax)

    reinitialiser(page)

    # ── Introduction ───────────────────────────────────────────────
    verifier(page, "Introduction")
    capture(page, "app-introduction")
    grand(page, 1300)
    capture(page, "app-intro-tableau", ".card-body:has(#ui_intro)")
    normal(page)
    page.locator("#plot_anscombe").scroll_into_view_if_needed()
    attendre(page, 1.5)
    capture(page, "app-anscombe", "#plot_anscombe")

    # ── Galerie ────────────────────────────────────────────────────
    onglet(page, "Galerie cannonball")
    attendre(page, 3)
    verifier(page, "Galerie")
    capture(page, "app-galerie")
    grand(page, 2700)
    capture(page, "app-galerie-grille", ".card-body:has(#ui_galerie)")
    cocher(page, "reveler_canon", True)
    attendre(page, 2.5)
    verifier(page, "Galerie révélée")
    capture(page, "app-galerie-revelee", ".card-body:has(#ui_galerie)")
    cocher(page, "reveler_canon", False)
    normal(page)
    # Corrélation nulle : cas limite
    curseur(page, "r_cible", 0)
    page.locator("#btn_canon").click(); attendre(page, 3)
    verifier(page, "Galerie r = 0")
    curseur(page, "r_cible", -0.95)
    nombre(page, "n_canon", 10)
    page.locator("#btn_canon").click(); attendre(page, 3)
    verifier(page, "Galerie r = −0,95, N = 10")
    reinitialiser(page)

    # ── Simulation : modèle de référence ──────────────────────────
    onglet(page, "Simulation")
    attendre(page, 2)
    verifier(page, "Simulation référence")
    capture(page, "app-simulation-reference")
    capture(page, "app-sim-barre", ".sidebar:visible")

    # Courbure avec X normale centrée, relation vraie affichée
    curseur(page, "courb", 0.5)
    cocher(page, "show_vraie", True)
    attendre(page, 1)
    verifier(page, "Courbure normale")
    capture(page, "app-courbure-normale", ".tab-pane.active .tab-pane.active:visible")
    # Courbure avec X uniforme
    choisir(page, "dist_x", "Uniforme")
    verifier(page, "Courbure uniforme")
    capture(page, "app-courbure-uniforme", ".tab-pane.active .tab-pane.active:visible")

    # Postulats avec courbure (X uniforme)
    onglet(page, "Postulats", "sub")
    attendre(page, 1.2)
    verifier(page, "Résidus courbure")
    capture(page, "app-residus-courbure", "#plot_resid")
    cocher(page, "show_vraie", False)
    reinitialiser(page)

    # ── Hétéroscédasticité ─────────────────────────────────────────
    onglet(page, "Simulation")
    curseur(page, "hetero", 1.5)
    onglet(page, "Postulats", "sub")
    cocher(page, "show_dispersion", True)
    attendre(page, 1)
    verifier(page, "Hétéro résidus")
    capture(page, "app-residus-hetero", "#plot_resid")
    radio(page, "resid_axe", "x")
    verifier(page, "Hétéro résidus vs X")
    onglet(page, "Tests", "sub2") if False else page.locator("a.nav-link", has_text="Tests").first.click()
    attendre(page, 1.5)
    verifier(page, "Tests hétéro")
    capture(page, "app-tests-hetero", ".tab-pane.active .tab-pane.active .tab-pane.active:visible")
    reinitialiser(page)

    # ── Queues lourdes / asymétrie : QQ-plot ──────────────────────
    onglet(page, "Simulation")
    curseur(page, "df_err", 4)
    onglet(page, "Postulats", "sub")
    page.locator("a.nav-link", has_text="QQ-plot").first.click(); attendre(page, 1.2)
    verifier(page, "QQ queues lourdes")
    capture(page, "app-qq-queues", "#plot_qq")
    curseur(page, "df_err", 30)
    curseur(page, "asymetrie", 2.5)
    attendre(page, 1)
    capture(page, "app-qq-asymetrie", "#plot_qq")
    reinitialiser(page)

    # ── Observations perturbées : Cook ─────────────────────────────
    onglet(page, "Simulation")
    curseur(page, "n_outliers", 5)
    onglet(page, "Postulats", "sub")
    page.locator("a.nav-link", has_text="Tests").first.click(); attendre(page, 1.5)
    verifier(page, "Cook perturbées")
    capture(page, "app-cook", "#plot_cook")
    capture(page, "app-synthese", "#ui_synthese")
    reinitialiser(page)

    # ── Interprétation (référence) ────────────────────────────────
    onglet(page, "Simulation")
    onglet(page, "Interprétation", "sub")
    attendre(page, 1)
    verifier(page, "Interprétation")
    grand(page, 1500)
    capture(page, "app-interpretation", ".tab-pane.active .tab-pane.active:visible")
    normal(page)

    # ── Répétitions ────────────────────────────────────────────────
    onglet(page, "Répétitions", "sub")
    page.locator("#btn_rep").click()
    attendre(page, 3)
    verifier(page, "Répétitions référence")
    grand(page, 1700)
    capture(page, "app-repetitions-reference", ".tab-pane.active .tab-pane.active:visible")
    normal(page)
    curseur(page, "hetero", 1)
    page.locator("#btn_rep").click(); attendre(page, 3)
    verifier(page, "Répétitions hétéro")
    capture(page, "app-repetitions-hetero", "#ui_repetitions")

    # ── Cas limites ────────────────────────────────────────────────
    reinitialiser(page)
    onglet(page, "Simulation")
    curseur(page, "bruit", 0)
    verifier(page, "Bruit nul (message attendu)")
    txt = page.locator(".tab-pane.active").first.inner_text()
    if "ajustement est parfait" not in txt:
        erreurs.append("Bruit nul : message de validation absent")
    curseur(page, "courb", 0.3)
    verifier(page, "Bruit nul + courbure")
    curseur(page, "bruit", 1); curseur(page, "courb", 0); curseur(page, "slp", 0)
    onglet(page, "Postulats", "sub"); verifier(page, "Pente nulle résidus")
    for d in ["Exponentielle", "Chi-carré"]:
        choisir(page, "dist_x", d); verifier(page, "Distribution " + d)
    nombre(page, "n_sim", 20); verifier(page, "N = 20")
    nombre(page, "n_sim", 500); verifier(page, "N = 500")
    nombre(page, "n_sim", 7); txt = page.locator("body").inner_text()
    if "entier entre 20 et 500" not in txt:
        erreurs.append("N = 7 : message de validation absent")

    nav.close()

print("\n=== ERREURS ===" if erreurs else "\n=== Aucune erreur ===")
for e in erreurs:
    print(" -", e)
