#!/usr/bin/env Rscript
# =============================================================================
#  Science Watch — veille bibliographique quotidienne
#  PubMed (dont « ahead of print ») + prépublications via Europe PMC
#  Synthèse de chaque nouvel article par Claude, à partir du résumé uniquement.
#  Sortie : docs/articles.json (affiché par docs/index.html)
# =============================================================================

invisible(Sys.setlocale("LC_CTYPE", "C.UTF-8"))  # accents corrects quel que soit le système
suppressPackageStartupMessages({
  library(httr2)
  library(xml2)
  library(jsonlite)
})

CFG <- list(
  jours_recherche = as.integer(Sys.getenv("JOURS_RECHERCHE", "3")),  # fenêtre glissante (rattrape week-ends / ratés)
  jours_affiches  = 90L,     # au-delà : archive mensuelle seulement
  jours_reessai   = 7L,      # réessaie les synthèses manquantes pendant 7 jours
  max_syntheses   = 400L,    # plafond de sécurité par exécution
  max_par_theme   = 1000L,
  modele          = Sys.getenv("CLAUDE_MODEL", "claude-haiku-5-5"),
  themes          = "themes.txt",
  flux            = "docs/articles.json",
  meta            = "docs/meta.json",
  archive         = "docs/archive"
)

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a
log_msg <- function(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n")
aujourdhui <- function() as.Date(format(Sys.time(), tz = "Europe/Paris"))

# --------------------------------------------------------------------------- thèmes
lire_themes <- function(fichier = CFG$themes) {
  lignes <- readLines(fichier, encoding = "UTF-8", warn = FALSE)
  themes <- list(); cur <- list()
  vider <- function() {
    if (!is.null(cur$nom) && nzchar(cur$nom) && !identical(tolower(cur$actif %||% "oui"), "non"))
      themes[[length(themes) + 1]] <<- cur
    cur <<- list()
  }
  for (l in c(lignes, "")) {
    l <- trimws(l)
    if (l == "") { vider(); next }
    if (startsWith(l, "#")) next
    m <- regmatches(l, regexec("^([A-Za-z]+)\\s*:\\s*(.*)$", l))[[1]]
    if (length(m) == 3) cur[[tolower(m[2])]] <- trimws(m[3])
  }
  themes
}

# --------------------------------------------------------------------------- HTTP
requete <- function(url) {
  request(url) |>
    req_user_agent("science-watch/2.0 (veille personnelle; GitHub Actions)") |>
    req_timeout(90) |>
    req_retry(max_tries = 4, backoff = function(i) 5 * i)
}

ncbi_params <- function() {
  p <- list(tool = "science_watch")
  if (nzchar(Sys.getenv("NCBI_EMAIL")))   p$email   <- Sys.getenv("NCBI_EMAIL")
  if (nzchar(Sys.getenv("NCBI_API_KEY"))) p$api_key <- Sys.getenv("NCBI_API_KEY")
  p
}
pause_ncbi <- function() Sys.sleep(if (nzchar(Sys.getenv("NCBI_API_KEY"))) 0.15 else 0.4)

# --------------------------------------------------------------------------- PubMed
pubmed_rechercher <- function(terme, jours) {
  base <- "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esearch.fcgi"
  p <- c(list(db = "pubmed", term = terme, reldate = jours, datetype = "edat",
              retmax = CFG$max_par_theme, retmode = "json"), ncbi_params())
  pause_ncbi()
  r <- requete(base) |> req_body_form(!!!p) |> req_perform() |> resp_body_json()
  n <- as.integer(r$esearchresult$count %||% 0)
  ids <- unlist(r$esearchresult$idlist)
  if (n > length(ids)) log_msg("  ! ", n, " résultats, seuls ", length(ids), " récupérés")
  ids %||% character(0)
}

pubmed_recuperer <- function(ids) {
  if (!length(ids)) return(list())
  base <- "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/efetch.fcgi"
  out <- list()
  for (lot in split(ids, ceiling(seq_along(ids) / 200))) {
    p <- c(list(db = "pubmed", id = paste(lot, collapse = ","), retmode = "xml"), ncbi_params())
    pause_ncbi()
    x <- requete(base) |> req_body_form(!!!p) |> req_perform() |> resp_body_string() |> read_xml()
    out <- c(out, lapply(xml_find_all(x, "//PubmedArticle"), pubmed_analyser))
  }
  out
}

texte <- function(node, xpath) {
  v <- xml_text(xml_find_first(node, xpath))
  if (is.na(v)) NA_character_ else trimws(gsub("\\s+", " ", v))
}

date_xml <- function(node) {
  if (inherits(node, "xml_missing")) return(NA_character_)
  y <- texte(node, "./Year"); if (is.na(y)) return(NA_character_)
  m <- texte(node, "./Month"); d <- texte(node, "./Day")
  if (!is.na(m) && !grepl("^\\d+$", m)) m <- match(substr(m, 1, 3), month.abb)
  if (is.na(m)) return(y)
  if (is.na(d)) return(sprintf("%s-%02d", y, as.integer(m)))
  sprintf("%s-%02d-%02d", y, as.integer(m), as.integer(d))
}

pubmed_analyser <- function(n) {
  art  <- xml_find_first(n, "./MedlineCitation/Article")
  pmid <- texte(n, "./MedlineCitation/PMID")
  abs_nodes <- xml_find_all(art, "./Abstract/AbstractText")
  resume <- paste(vapply(abs_nodes, function(a) {
    lab <- xml_attr(a, "Label"); t <- trimws(xml_text(a))
    if (!is.na(lab) && nzchar(lab)) paste0(lab, ": ", t) else t
  }, ""), collapse = "\n")
  aut <- vapply(xml_find_all(art, "./AuthorList/Author"), function(a) {
    col <- texte(a, "./CollectiveName"); if (!is.na(col)) return(col)
    nom <- texte(a, "./LastName"); ini <- texte(a, "./Initials")
    if (is.na(nom)) "" else trimws(paste(nom, ini %||% ""))
  }, "")
  aut <- aut[nzchar(aut)]
  auteurs <- if (length(aut) > 6) paste(c(aut[1:5], "…", aut[length(aut)]), collapse = ", ") else paste(aut, collapse = ", ")
  # le DOI de l'article lui-même (et non ceux de ses références)
  doi <- texte(n, "./PubmedData/ArticleIdList/ArticleId[@IdType='doi']")
  date_pub <- date_xml(xml_find_first(art, "./ArticleDate"))
  if (is.na(date_pub)) date_pub <- date_xml(xml_find_first(art, "./Journal/JournalIssue/PubDate"))
  if (is.na(date_pub)) date_pub <- texte(art, "./Journal/JournalIssue/PubDate/MedlineDate")
  date_ajout <- date_xml(xml_find_first(n, "./PubmedData/History/PubMedPubDate[@PubStatus='pubmed']"))
  statut <- texte(n, "./PubmedData/PublicationStatus")
  list(
    id = paste0("pmid:", pmid), pmid = pmid, doi = doi,
    titre = texte(art, "./ArticleTitle"),
    auteurs = auteurs,
    revue = texte(art, "./Journal/Title"),
    revue_abrev = texte(art, "./Journal/ISOAbbreviation"),
    date_pub = date_pub,
    date_ajout = date_ajout %||% as.character(aujourdhui()),
    source = "PubMed",
    statut = if (identical(statut, "aheadofprint")) "Ahead of print" else NA_character_,
    types = xml_text(xml_find_all(art, "./PublicationTypeList/PublicationType")),
    url = paste0("https://pubmed.ncbi.nlm.nih.gov/", pmid, "/"),
    resume = resume
  )
}

# --------------------------------------------------------------------------- Europe PMC (prépublications)
epmc_rechercher <- function(q, debut, fin, limite = CFG$max_par_theme) {
  base <- "https://www.ebi.ac.uk/europepmc/webservices/rest/search"
  requete_txt <- sprintf("(%s) AND SRC:PPR AND FIRST_PDATE:[%s TO %s]", q, debut, fin)
  curseur <- "*"; out <- list()
  repeat {
    r <- requete(base) |>
      req_url_query(query = requete_txt, resultType = "core", format = "json",
                    pageSize = 500, cursorMark = curseur) |>
      req_perform() |> resp_body_json()
    res <- r$resultList$result
    if (!length(res)) break
    out <- c(out, lapply(res, epmc_analyser))
    suivant <- r$nextCursorMark %||% curseur
    if (identical(suivant, curseur) || length(out) >= limite) break
    curseur <- suivant
  }
  out
}

sans_html <- function(x) if (is.null(x)) "" else trimws(gsub("\\s+", " ", gsub("<[^>]+>", " ", x)))

epmc_analyser <- function(r) {
  doi <- r$doi %||% NA_character_
  serveur <- r$bookOrReportDetails$publisher %||% "Prépublication"
  aut <- r$authorString %||% ""
  if (nzchar(aut)) {
    a <- strsplit(sub("\\.$", "", aut), ", ")[[1]]
    if (length(a) > 6) aut <- paste(c(a[1:5], "…", a[length(a)]), collapse = ", ")
  }
  list(
    id = paste0("ppr:", r$id), pmid = NA_character_, doi = doi,
    titre = sans_html(r$title),
    auteurs = aut,
    revue = serveur, revue_abrev = serveur,
    date_pub = r$firstPublicationDate %||% NA_character_,
    date_ajout = r$firstPublicationDate %||% as.character(aujourdhui()),
    source = "Prépublication",
    statut = "Non relu par les pairs",
    types = "Preprint",
    url = if (!is.na(doi)) paste0("https://doi.org/", doi) else paste0("https://europepmc.org/article/PPR/", r$id),
    resume = sans_html(r$abstractText)
  )
}

epmc_resume <- function(ppr_id) {
  base <- "https://www.ebi.ac.uk/europepmc/webservices/rest/search"
  r <- requete(base) |>
    req_url_query(query = sprintf("EXT_ID:%s AND SRC:PPR", ppr_id), resultType = "core", format = "json") |>
    req_perform() |> resp_body_json()
  res <- r$resultList$result
  if (length(res)) sans_html(res[[1]]$abstractText) else ""
}

# --------------------------------------------------------------------------- Claude
TYPES_ETUDE <- c("Essai randomisé", "Méta-analyse / revue systématique", "Cohorte",
                 "Cas-témoins", "Transversale", "Cas clinique / série de cas",
                 "Étude expérimentale (animal)", "Étude in vitro / omique",
                 "Modèle prédictif / IA", "Revue narrative", "Éditorial / commentaire",
                 "Recommandations", "Autre")

PROMPT_SYSTEME <- paste0(
"Tu aides un néphrologue (MD, PhD, spécialiste de transplantation rénale) à faire sa veille bibliographique. ",
"Tu reçois le titre et le RÉSUMÉ d'un article (jamais le texte intégral). Rédige une synthèse factuelle en français.\n",
"Règles strictes :\n",
"- N'utilise QUE les informations du résumé. N'invente rien, ne complète pas avec tes connaissances.\n",
"- Recopie les chiffres exactement (effectifs, HR/OR/RR, IC95 %, p, AUC, suivi). Ne recalcule rien.\n",
"- Si une information est absente du résumé, écris « Non précisé dans le résumé ».\n",
"- « limites » : uniquement ce qui découle du design ou est déclaré dans le résumé (ex. rétrospectif, monocentrique, ",
"petit effectif, absence de groupe contrôle, critère de substitution, pas de validation externe). Pas de spéculation.\n",
"- Style télégraphique et précis, pas de formule de politesse.\n",
"Réponds UNIQUEMENT par un objet JSON valide, sans texte autour, avec exactement ces clés :\n",
'{"en_une_phrase": "message principal en une phrase",\n',
' "type_etude": "une valeur parmi : ', paste(TYPES_ETUDE, collapse = " | "), '",\n',
' "question": "objectif / question de recherche",\n',
' "population": "population, effectif, centres, pays, période",\n',
' "methodes": "design, intervention/exposition, comparateur, critère principal, suivi",\n',
' "resultats": ["résultat clé chiffré 1", "résultat clé chiffré 2", "..."],\n',
' "conclusion": "conclusion des auteurs",\n',
' "limites": "limites identifiables"}'
)

extraire_json <- function(txt) {
  txt <- gsub("^```(json)?|```$", "", trimws(txt))
  d <- regexpr("\\{", txt); f <- max(gregexpr("\\}", txt)[[1]])
  if (d < 0 || f < d) stop("pas de JSON dans la réponse")
  fromJSON(substr(txt, d, f), simplifyVector = TRUE)
}

SCHEMA_SYNTHESE <- list(
  type = "object",
  properties = list(
    en_une_phrase = list(type = "string"),
    type_etude    = list(type = "string", enum = TYPES_ETUDE),
    question      = list(type = "string"),
    population    = list(type = "string"),
    methodes      = list(type = "string"),
    resultats     = list(type = "array", items = list(type = "string")),
    conclusion    = list(type = "string"),
    limites       = list(type = "string")
  ),
  required = c("en_une_phrase", "type_etude", "question", "population",
               "methodes", "resultats", "conclusion", "limites"),
  additionalProperties = FALSE
)
SORTIE_STRUCTUREE <- TRUE   # désactivée automatiquement si l'API la refuse

appel_claude <- function(msg, structuree) {
  corps <- list(model = CFG$modele, max_tokens = 4000, system = PROMPT_SYSTEME,
                messages = list(list(role = "user", content = msg)))
  if (structuree) corps$output_config <- list(format = list(type = "json_schema", schema = SCHEMA_SYNTHESE))
  request("https://api.anthropic.com/v1/messages") |>
    req_headers(`x-api-key` = Sys.getenv("ANTHROPIC_API_KEY"), `anthropic-version` = "2023-06-01") |>
    req_body_json(corps, auto_unbox = TRUE) |>
    req_timeout(180) |>
    req_retry(max_tries = 4, is_transient = function(r) resp_status(r) %in% c(429, 500, 502, 503, 529),
              backoff = function(i) 10 * i) |>
    req_error(is_error = function(r) FALSE) |>
    req_perform()
}

claude_synthese <- function(it) {
  if (!nzchar(Sys.getenv("ANTHROPIC_API_KEY")) || is.null(it$resume) || nchar(it$resume) < 150) return(NULL)
  msg <- paste0(
    "Titre : ", it$titre, "\n",
    "Source : ", it$revue %||% "", " (", it$source, ")\n",
    "Types de publication indexés : ", paste(it$types, collapse = ", "), "\n\n",
    "Résumé :\n", it$resume)
  for (essai in 1:2) {
    rep <- appel_claude(msg, SORTIE_STRUCTUREE)
    if (resp_status(rep) == 400 && SORTIE_STRUCTUREE &&
        grepl("output_config|json_schema|schema", resp_body_string(rep), ignore.case = TRUE)) {
      log_msg("  sortie structurée refusée par l'API : repli sur le mode texte")
      SORTIE_STRUCTUREE <<- FALSE
      rep <- appel_claude(msg, FALSE)
    }
    if (resp_status(rep) != 200)
      stop(sprintf("API Claude HTTP %s : %s", resp_status(rep), substr(resp_body_string(rep), 1, 300)))
    r <- resp_body_json(rep)
    txt <- paste(vapply(r$content, function(b) if (identical(b$type, "text")) b$text %||% "" else "", ""), collapse = "")
    s <- tryCatch(extraire_json(txt), error = function(e) NULL)
    if (!is.null(s)) break
    if (essai == 2) stop(sprintf("réponse illisible (stop_reason=%s, blocs=%s) : %s",
                                 r$stop_reason %||% "?",
                                 paste(vapply(r$content, function(b) b$type %||% "?", ""), collapse = "+"),
                                 substr(gsub("\\s+", " ", txt), 1, 160)))
  }
  s$resultats <- I(as.character(unlist(s$resultats)))
  s$modele <- CFG$modele
  s
}

# --------------------------------------------------------------------------- stockage
cle_article <- function(it) if (!is.na(it$doi %||% NA) && nzchar(it$doi)) tolower(it$doi) else it$id

normaliser <- function(it) {   # après lecture JSON (listes -> vecteurs)
  it$themes <- as.character(unlist(it$themes))
  it$types  <- as.character(unlist(it$types))
  for (k in c("pmid", "doi", "statut", "date_pub", "revue_abrev"))
    if (is.null(it[[k]])) it[k] <- list(NA_character_)
  if (!is.null(it$synthese)) it$synthese$resultats <- as.character(unlist(it$synthese$resultats))
  it
}

lire_json <- function(f) {
  if (!file.exists(f)) return(list())
  x <- fromJSON(f, simplifyVector = FALSE)
  lapply(x, normaliser)
}

pour_json <- function(it) {
  it$resume <- NULL                      # les résumés (droits des éditeurs) ne sont pas publiés
  it$themes <- I(it$themes); it$types <- I(it$types)
  if (!is.null(it$synthese)) it$synthese$resultats <- I(it$synthese$resultats)
  it
}

ecrire_json <- function(x, f) {
  dir.create(dirname(f), showWarnings = FALSE, recursive = TRUE)
  writeLines(toJSON(lapply(x, pour_json), auto_unbox = TRUE, null = "null", na = "null"), f, useBytes = TRUE)
}

# --------------------------------------------------------------------------- programme principal
main <- function() {
  t0 <- Sys.time()
  themes <- lire_themes()
  log_msg(length(themes), "thèmes actifs ; fenêtre de", CFG$jours_recherche, "jours")
  fin <- aujourdhui()

  # 1. articles existants + index de dédoublonnage (par DOI et par identifiant)
  existants <- lire_json(CFG$flux)
  index <- new.env()
  enregistrer <- function(it, pos) {
    assign(cle_article(it), pos, envir = index); assign(it$id, pos, envir = index)
  }
  for (i in seq_along(existants)) enregistrer(existants[[i]], i)

  nouveaux <- list(); erreurs <- character(0); bilan <- list()
  ajouter_theme <- function(pos, theme) {        # pos > 0 : existant ; pos < 0 : nouveau
    if (pos > 0) existants[[pos]]$themes <<- union(existants[[pos]]$themes, theme)
    else nouveaux[[-pos]]$themes <<- union(nouveaux[[-pos]]$themes, theme)
  }
  position <- function(k) if (exists(k, envir = index, inherits = FALSE)) get(k, envir = index) else NULL
  ajouter <- function(it, theme) {
    pos <- position(cle_article(it)) %||% position(it$id)
    if (!is.null(pos)) return(ajouter_theme(pos, theme))
    it$themes <- theme; it$synthese <- NULL; it$premiere_vue <- as.character(fin)
    nouveaux[[length(nouveaux) + 1]] <<- it
    enregistrer(it, -length(nouveaux))
  }

  # 2. collecte
  for (th in themes) {
    n_pm <- n_pp <- 0
    if (nzchar(th$pubmed %||% "")) tryCatch({
      ids <- pubmed_rechercher(th$pubmed, CFG$jours_recherche)
      n_pm <- length(ids)
      a_telecharger <- character(0)
      for (id in ids) {
        pos <- position(paste0("pmid:", id))
        if (is.null(pos)) a_telecharger <- c(a_telecharger, id) else ajouter_theme(pos, th$nom)
      }
      for (it in pubmed_recuperer(a_telecharger)) ajouter(it, th$nom)
    }, error = function(e) erreurs <<- c(erreurs, sprintf("PubMed / %s : %s", th$nom, conditionMessage(e))))
    if (nzchar(th$preprints %||% "")) tryCatch({
      res <- epmc_rechercher(th$preprints, fin - 7, fin)  # 7 j : Europe PMC indexe avec retard
      n_pp <- length(res)
      for (it in res) ajouter(it, th$nom)
    }, error = function(e) erreurs <<- c(erreurs, sprintf("Prépublications / %s : %s", th$nom, conditionMessage(e))))
    log_msg(sprintf("  %-35s PubMed %4d | prépublications %4d", th$nom, n_pm, n_pp))
    bilan[[th$nom]] <- list(pubmed = n_pm, preprints = n_pp)
  }
  log_msg(length(nouveaux), "nouveaux articles")

  # 3. synthèses manquantes récentes : on récupère à nouveau le résumé
  limite_reessai <- fin - CFG$jours_reessai
  a_reessayer <- which(vapply(existants, function(e)
    is.null(e$synthese) && !isTRUE(e$sans_resume) && as.Date(e$premiere_vue %||% "1900-01-01") >= limite_reessai, TRUE))
  if (length(a_reessayer) && nzchar(Sys.getenv("ANTHROPIC_API_KEY"))) {
    pm <- vapply(existants[a_reessayer], function(e) e$pmid %||% NA_character_, "")
    resumes <- tryCatch({
      r <- pubmed_recuperer(na.omit(pm))
      setNames(vapply(r, `[[`, "", "resume"), vapply(r, `[[`, "", "id"))
    }, error = function(e) character(0))
    for (i in a_reessayer) {
      e <- existants[[i]]
      existants[[i]]$resume <- if (startsWith(e$id, "pmid:")) resumes[e$id] %||% ""
                               else tryCatch(epmc_resume(sub("^ppr:", "", e$id)), error = function(x) "")
    }
  }

  # 4. synthèses
  n_ok <- 0; n_err <- 0
  synthetiser <- function(it, marquer_sans_resume = TRUE) {
    if (n_ok + n_err >= CFG$max_syntheses) return(it)
    if (is.null(it$resume) || nchar(it$resume) < 150) {
      if (marquer_sans_resume) it$sans_resume <- TRUE
      return(it)
    }
    s <- tryCatch(claude_synthese(it), error = function(e) {
      n_err <<- n_err + 1
      if (n_err <= 3) erreurs <<- c(erreurs, paste("Synthèse :", conditionMessage(e)))
      NULL
    })
    if (!is.null(s)) { it$synthese <- s; n_ok <<- n_ok + 1 }
    it
  }
  if (nzchar(Sys.getenv("ANTHROPIC_API_KEY"))) {
    nouveaux <- lapply(nouveaux, synthetiser)
    if (length(a_reessayer)) existants[a_reessayer] <- lapply(existants[a_reessayer], synthetiser, marquer_sans_resume = FALSE)
  } else {
    log_msg("ANTHROPIC_API_KEY absente : pas de synthèse")
  }
  log_msg(n_ok, "synthèses réussies,", n_err, "échecs")

  # 5. écriture : flux (90 j) + archives mensuelles
  tous <- c(nouveaux, existants)
  tous <- tous[order(vapply(tous, function(e) e$date_ajout %||% "", ""), decreasing = TRUE)]
  recent <- vapply(tous, function(e) {
    d <- suppressWarnings(as.Date(substr(e$premiere_vue %||% e$date_ajout, 1, 10)))
    is.na(d) || d >= fin - CFG$jours_affiches
  }, TRUE)
  ecrire_json(tous[recent], CFG$flux)

  mois <- unique(substr(vapply(nouveaux, function(e) e$premiere_vue, ""), 1, 7))
  for (m in mois) {
    f <- file.path(CFG$archive, paste0(m, ".json"))
    arch <- lire_json(f)
    ids_arch <- vapply(arch, `[[`, "", "id")
    for (it in tous[vapply(tous, function(e) startsWith(e$premiere_vue %||% "", m), TRUE)]) {
      j <- match(it$id, ids_arch)
      if (is.na(j)) arch[[length(arch) + 1]] <- it else arch[[j]] <- it
    }
    ecrire_json(arch, f)
  }

  meta <- list(
    mise_a_jour = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z", tz = "Europe/Paris"),
    nouveaux = length(nouveaux), syntheses = n_ok, echecs_synthese = n_err,
    total_affiche = sum(recent), themes = I(vapply(themes, `[[`, "", "nom")),
    bilan = bilan, erreurs = I(erreurs), modele = CFG$modele,
    duree_s = round(as.numeric(difftime(Sys.time(), t0, units = "secs")))
  )
  writeLines(toJSON(meta, auto_unbox = TRUE, pretty = TRUE), CFG$meta, useBytes = TRUE)
  if (length(erreurs)) { log_msg("Erreurs :"); for (e in erreurs) log_msg(" -", e) }

  # échec global (aucune source n'a répondu) -> le workflow échoue et GitHub envoie un e-mail
  n_sources <- sum(nzchar(vapply(themes, function(t) t$pubmed %||% "", ""))) +
               sum(nzchar(vapply(themes, function(t) t$preprints %||% "", "")))
  n_err_src <- sum(grepl("^(PubMed|Prépublications) /", erreurs))
  if (n_sources > 0 && n_err_src >= n_sources) quit(status = 1)
}

if (sys.nframe() == 0L) main()
