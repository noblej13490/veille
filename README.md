# Science Watch — veille bibliographique automatique

Chaque matin vers 5 h 15 (heure de Paris), le site est mis à jour avec :
- les nouveaux articles **PubMed** de chaque thème, y compris ceux en *ahead of print* ;
- les **prépublications** de bioRxiv, medRxiv, Research Square, etc. (via Europe PMC) ;
- une **synthèse par Claude** de chaque nouvel article (question, population, méthodes, résultats chiffrés, conclusion, limites), faite **à partir du résumé uniquement**.

Le résultat est un site web (lisible sur ordinateur et téléphone) avec :
- les onglets **Ma veille**, **Culture scientifique** (Nature et Science, tous sujets), **Favoris**, **À garder** et **Corbeille** ;
- des filtres par thème, source, type d'étude et période, et une recherche ;
- un **filtre par liste de revues** (les grandes revues de néphrologie, transplantation, immunologie et médecine générale), modifiable ;
- un **éditeur de thèmes** directement sur le site (bouton ⚙ Thèmes).

| Élément | Coût |
|---|---|
| GitHub Actions et GitHub Pages (dépôt public) | gratuit |
| PubMed, Europe PMC | gratuit |
| Synthèses Claude (Haiku 5.5) | environ 1 à 3 $ par mois, pris sur les crédits API inclus dans l'abonnement Max |

---

## Installation (environ 20 minutes, une seule fois)

L'ordre des étapes compte : le workflow (étape 6) doit être ajouté **en dernier**.

### 1. Récupérer la clé API Claude (crédits inclus dans Max)
1. Sur **claude.ai** : *Settings > Billing*, section **API credits**, cliquer sur **Link organization**. Créer l'organisation Console si on vous le propose.
2. Sur **platform.claude.com** : *API Keys > Create Key*, nom `science-watch`. **Copier la clé** : elle ne s'affiche qu'une fois.
3. **N'ajoutez pas de carte bancaire et n'activez pas l'auto-reload.** Si les crédits sont épuisés, les synthèses s'arrêtent jusqu'au mois suivant, sans aucune facturation.

### 2. Créer un nouveau dépôt GitHub public
1. Aller sur **github.com/new**.
2. Nom du dépôt : `veille`. Le site aura pour adresse `https://<votre-identifiant>.github.io/veille/`.
3. Cocher **Public** et **Add a README file**, puis cliquer sur **Create repository**.

> L'ancien dépôt `science-watch` (Flask / Render) n'est plus utile. Vous pouvez l'archiver ou le supprimer. Rien n'est à faire sur Render.

### 3. Déposer les fichiers
1. Décompresser `science-watch.zip` sur votre ordinateur.
2. Dans le nouveau dépôt : **Add file > Upload files**.
3. Glisser-déposer les dossiers **`R`** et **`docs`**, ainsi que les fichiers **`themes.txt`** et **`README.md`** (accepter le remplacement du README).
4. Cliquer sur **Commit changes**.

Le dossier `.github` est invisible dans le Finder : il sera créé à l'étape 6.

### 4. Enregistrer les secrets
Dans le dépôt : *Settings > Secrets and variables > Actions > **New repository secret***.

| Name | Secret |
|---|---|
| `ANTHROPIC_API_KEY` | la clé copiée à l'étape 1 |
| `NCBI_EMAIL` | votre adresse e-mail (demandée par le NCBI pour l'usage de son API) |
| `NCBI_API_KEY` | *facultatif* : clé gratuite créée dans votre compte NCBI, qui accélère les requêtes |

Les secrets ne sont jamais visibles publiquement, même dans un dépôt public.

### 5. Activer le site
*Settings > Pages > Build and deployment > Source* : choisir **GitHub Actions**.

### 6. Ajouter le workflow (déclenche la première veille)
1. **Add file > Create new file**.
2. Dans le champ du nom, taper exactement : `.github/workflows/veille.yml`.
3. Coller tout le contenu du fichier `veille.yml` fourni.
4. Cliquer sur **Commit changes**.

### 7. Vérifier
1. Ouvrir l'onglet **Actions** : « Veille quotidienne » tourne pendant 3 à 10 minutes. Le premier passage synthétise tout ce qui est paru dans les 3 derniers jours.
2. Une **coche verte** signifie que le site est en ligne : `https://<votre-identifiant>.github.io/veille/`.
3. Sur téléphone, ouvrir le site puis utiliser **Partager > Sur l'écran d'accueil** (iPhone) ou **⋮ > Ajouter à l'écran d'accueil** (Android). Le site s'ouvre ensuite comme une application.

---

## Utilisation au quotidien

- **Modifier les thèmes et la liste de revues** : bouton **⚙ Thèmes** sur le site, puis **Enregistrer sur GitHub**. La veille se relance d'elle-même.
  - La première fois sur chaque appareil, le site demande un **jeton GitHub** : sur github.com/settings/personal-access-tokens/new, choisir *Only select repositories* → `veille`, *Permissions* → **Contents : Read and write**, expiration 1 an. Le jeton reste dans le navigateur.
  - On peut aussi modifier `themes.txt` directement sur GitHub (icône crayon ✏️).
  - Testez d'abord chaque requête sur pubmed.ncbi.nlm.nih.gov, et sur europepmc.org pour la ligne `preprints:`.
  - `actif: non` met un thème en pause.
  - Les nouveaux thèmes ne remontent que les articles des 3 derniers jours : pas d'historique rétroactif.
- **Lancer la veille à la main** : *Actions > Veille quotidienne > Run workflow*.
- **Lu / non lu** : ouvrir une synthèse marque l'article comme lu ; le rond ● / ○ bascule à la main ; « ✓ Tout marquer lu » traite la liste affichée. Le chiffre des onglets Ma veille et Culture = articles non lus.
- **★ Favoris** = à lire plus tard (disparaît avec l'article après 3 mois). **📁 À garder** = conservé définitivement, exportable vers Zotero (RIS).
- Ces marqueurs sont enregistrés **dans le navigateur de chaque appareil** (sur iPhone, l'icône d'écran d'accueil et Safari sont deux espaces séparés). Pour les transférer : onglet À garder > **Sauvegarder**, puis **Importer** sur l'autre appareil.
- **📝 Notes** : ajoute 4 à 5 lignes (synthèse + lien) dans votre fichier R Markdown, sous la section choisie (présélection automatique à vérifier). Le fichier doit être dans un dépôt GitHub **privé** ; réglages dans ⚙ Thèmes > Fichier de notes. Faire `git pull` dans RStudio avant d'éditer le fichier.
- **Durée de conservation** : les articles disparaissent automatiquement 3 mois après leur apparition, sauf ceux rangés dans À garder.
- **Liste de revues** : seuls les articles PubMed des revues listées (abréviation PubMed, ex. « Kidney Int ») sont gardés. La liste ne s'applique pas aux prépublications ni aux thèmes « culture ». Modifier la liste ou un thème déclenche un rattrapage sur 14 jours.
- **Historique** : le site affiche les 90 derniers jours. Tout est conservé, mois par mois, dans `docs/archive/`.

## En cas de problème

GitHub envoie un e-mail lorsqu'une exécution échoue. Ouvrez alors *Actions*, puis le passage en rouge, puis l'étape **Collecte et synthèses**.

| Message | Cause | Solution |
|---|---|---|
| `HTTP 401` | clé API erronée | recréer le secret `ANTHROPIC_API_KEY` |
| `HTTP 400` … `credit balance` | crédits du mois épuisés | attendre le mois suivant, ou réduire les thèmes trop larges |
| `PubMed / … : HTTP 429` | trop de requêtes NCBI | ajouter le secret `NCBI_API_KEY` |
| e-mail « scheduled workflow disabled » | GitHub suspend les tâches planifiées des dépôts sans activité depuis 60 jours | *Actions > Veille quotidienne > Enable workflow* |

Les erreurs partielles (un thème, quelques synthèses) s'affichent aussi en rouge en haut du site. Une synthèse qui échoue est retentée automatiquement pendant 7 jours.

Pour voir la consommation de crédits : *platform.claude.com > Usage*.

## Limites à connaître

- **Synthèse = résumé reformulé.** Claude ne lit ni le texte intégral ni les tableaux. Il ne peut donc pas juger la qualité méthodologique au-delà de ce que dit le résumé. Vérifiez toujours les chiffres sur la source avant de les citer.
- **« In press »** : seuls les articles déjà déposés dans PubMed (*ahead of print*) sont couverts, ce qui inclut la plupart des grandes revues de néphrologie et de transplantation. Les revues absentes de PubMed ne sont pas couvertes.
- **Thèmes larges** : *Chronic kidney disease* et *General nephrology* peuvent remonter plusieurs dizaines d'articles par jour. Resserrez ces requêtes si la liste devient illisible.
- **Contenu public** : le site n'est pas référencé par les moteurs de recherche (`noindex`), mais il est accessible à toute personne qui connaît l'adresse. Seuls les titres, les liens et les synthèses sont publiés, jamais les résumés des éditeurs.

## Fichiers

```
themes.txt                     thèmes et requêtes (à modifier)
R/veille.R                     collecte PubMed + Europe PMC, synthèses Claude
.github/workflows/veille.yml   planification quotidienne et publication du site
docs/index.html                le site
docs/articles.json             articles des 90 derniers jours (généré)
```

Réglages modifiables en haut de `R/veille.R` : fenêtre de recherche, durée d'affichage, plafond de synthèses, modèle (`CLAUDE_MODEL`).
