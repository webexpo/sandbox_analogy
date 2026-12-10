# Code des figures « bac à sable » — a priori bayésiens (Expostats, IHDA, EDD, IHSTAT_Bayes, WEBEXPO)

Toutes les commandes se lancent **depuis la racine du dépôt** : faire `setwd()` sur ce dossier, ou l'ouvrir comme projet RStudio.

## Démarrage rapide

```r
install.packages(c("base64enc", "png", "rsvg"))   # rsvg : seulement pour les PNG haute résolution
source("run_all.R")                                # environ 3 minutes ; résultats dans output/
```

Pour la version PowerPoint de la diapo de synthèse (Node.js requis) :

```sh
npm install          # installe pptxgenjs (voir package.json)
npm run slide        # = node fig10d_slide_pptx.js -> output/fig10_slide.pptx
```

## Organisation

| Chemin | Rôle |
|---|---|
| `R/render.R` | calcul « jouet » (a priori, vraisemblance, a posteriori) et moteur de rendu 3D (`draw_box`) |
| `R/svg_tools.R` | assemblage SVG : rognage des PNG, textes éditables, légendes, `svg_to_png()` |
| `figNN_*.R` | un script par figure |
| `run_all.R` | reconstruit toutes les figures (chaque script dans sa propre session R) |
| `fig10d_slide_pptx.js` | version PowerPoint de la diapo F10 (Node + pptxgenjs) |
| `js/apply_theme.js` | applique les couleurs du thème au fichier .pptx produit par pptxgenjs |
| `output/` | résultats : `figN_*.svg` (textes éditables) et `figN_*_hi.png` (6000 px) |
| `doc/` | texte explicatif (.docx) et diapo de synthèse |
| `tmp/` | images intermédiaires, créé automatiquement ; peut être vidé, non versionné |

## Figures

| Script | Sortie (`output/`) | Contenu |
|---|---|---|
| `fig01_posterior.R` | `fig1_posterior` | a posteriori en 3D et vue de dessus |
| `fig02_interval.R` | `fig2_interval` | intervalle à 95 % de ln(GM/OEL), vitres verticales |
| `fig03_bands.R` | `fig3_bands` | catégories de P95 (vitre 10–50 / 50–100 % visible à travers le sable) |
| `fig04_bayes.R` | `fig4_bayes` | a priori × vraisemblance → a posteriori |
| `fig05_expostats_prior.R` | `fig5_expostats_prior` | a priori Expostats, parts des catégories |
| `fig06_ihda_edd.R` | `fig6_ihda_edd` | IHDA (hauteur) vs EDD (quantité), 20 % par catégorie |
| `fig07_ihstat_priors.R` | `fig7_ihstat_priors` | les 3 a priori d'IHSTAT_Bayes 2.0 |
| `fig08_jeffreys_prior.R` | `fig8_jeffreys_prior` | a priori de Jeffreys (axes inversés) |
| `fig09_webexpo_edd.R` | `fig9_webexpo_edd` | WEBEXPO (plans) vs EDD (rampes) |
| `fig10a_panels.R` → `fig10b_panel_expostats.R` → `fig10c_slide.R` | `fig10_slide` | diapo de synthèse, en 3 étapes dans cet ordre |
| `fig10d_slide_pptx.js` | `fig10_slide.pptx` | même diapo en PowerPoint (après `fig10c`) |

## Points à savoir

- Un script peut fixer `ng`, `mu_rng`, `sg_rng` **avant** `source("R/render.R")`. C'est pourquoi `run_all.R`
  lance chaque script dans une session R séparée. Si vous lancez les scripts à la main, redémarrez R entre deux scripts.
- Sans le paquet `rsvg`, seuls les SVG sont écrits.
- EDD (fig06, fig09, fig10) : `u[6]` est très grand, comme dans l'outil des auteurs. Il n'y a donc pas de coupure
  P95 ≤ 5×OEL ; c'est la limite GM ≤ 5×OEL qui s'applique.
