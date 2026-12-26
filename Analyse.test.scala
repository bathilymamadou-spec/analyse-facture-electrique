// Tests de la partie C (Analyse) — Oulimata
// Valeurs attendues ancrées hors du code : factures du LISEZMOI
// (43 kWh -> 5 746, troncature), formule du TP n°1 (200 kWh -> 27 435),
// consommations réelles du fichier (médiane de Fatou 45,5, août 117).
// Le test pipeline suppose les parties A et B écrites ; les autres ne
// dépendent que de la partie C.
// À déposer dans tests/ du dépôt du groupe, à côté de Facturation.test.scala.
// Lancer (une fois Lecture.scala déposé, car Entrees.scala appelle lireReleves) :
// scala-cli run Modeles.scala Lecture.scala Facturation.scala Analyse.scala Entrees.scala tests/Analyse.test.scala --main-class testsAnalyse

def verifier[A](nom: String, obtenu: A, attendu: A): Boolean =
  if obtenu == attendu then { println(s"OK    $nom"); true }
  else { println(s"ECHEC $nom : obtenu $obtenu, attendu $attendu"); false }

def releveTest(mois: Int, consommation: Int, ligne: Int): Releve =
  Releve(ligne, "Fatou NDIAYE", 2025, mois, 0, consommation)

// Consommations 2025 de Fatou, copiées du CSV du prof (lignes 2 à 14,
// ligne 6 rejetée) : triées 39, 42, 42, 42, 42, 43, 48, 50, 50, 53,
// 54, 117, médiane (43 + 48) / 2 = 45,5, août 117.
val fatou2025: List[Releve] = List(
  releveTest(1, 43, 2), releveTest(2, 50, 3), releveTest(3, 42, 4),
  releveTest(4, 39, 5), releveTest(5, 42, 7), releveTest(6, 54, 8),
  releveTest(7, 42, 9), releveTest(8, 117, 10), releveTest(9, 53, 11),
  releveTest(10, 42, 12), releveTest(11, 48, 13), releveTest(12, 50, 14)
)

@main def testsAnalyse(): Unit =
  val anomaliesFatou = detecterConsommationsAnormales(fatou2025, 2.0)

  val facturesTest = List(
    Facture("Fatou NDIAYE", 2025, 1, 43, 5746L),
    Facture("Fatou NDIAYE", 2025, 3, 42, 5640L),
    Facture("Ousmane FALL", 2025, 1, 137, 17782L)
  )
  val recap = recapitulerAbonne("Fatou NDIAYE", 2025, facturesTest)
  val recapVide = recapitulerAbonne("Aminata SARR", 2025, facturesTest)

  // Aminata : juillet, août (ligne 38), et le doublon d'août à index 0
  // (ligne 44). Le rapport doit signaler DEUX anomalies sur la ligne 44.
  val lectureAminata = ResultatLecture(
    releves = List(
      Releve(37, "Aminata SARR", 2025, 7, 30394, 224),
      Releve(38, "Aminata SARR", 2025, 8, 30940, 546),
      Releve(44, "Aminata SARR", 2025, 8, 0, 205)
    ),
    rejets = Nil
  )
  val rapportAminata = produireRapport(lectureAminata, parametresReels)
  val genresLigne44 = rapportAminata.anomalies
    .filter(_.numeroLigne == 44).map(_.genre).toSet

  val resultats = List(
    // detecterConsommationsAnormales
    verifier("anomalies liste vide", detecterConsommationsAnormales(Nil, 2.0), Nil),
    verifier("anomalies Fatou : une seule", anomaliesFatou.length, 1),
    verifier("anomalies Fatou : ligne 10", anomaliesFatou.headOption.map(_.numeroLigne), Some(10)),
    verifier("anomalies Fatou : genre", anomaliesFatou.headOption.map(_.genre), Some(TypeAnomalie.ConsommationElevee)),
    verifier("anomalies facteur 3 : aucune", detecterConsommationsAnormales(fatou2025, 3.0), Nil),
    verifier("anomalies médiane nulle : aucune",
      detecterConsommationsAnormales(List(releveTest(1, 0, 2), releveTest(2, 0, 3), releveTest(3, 50, 4)), 2.0), Nil),
    verifier("anomalies explication chiffrée",
      anomaliesFatou.headOption.map(_.explication.contains("117")), Some(true)),
    // recapitulerAbonne
    verifier("recap nbMois", recap.nbMois, 2),
    verifier("recap moisManquants", recap.moisManquants, List(2, 4, 5, 6, 7, 8, 9, 10, 11, 12)),
    verifier("recap consommationTotale", recap.consommationTotale, 85),
    verifier("recap montantTotalFcfa", recap.montantTotalFcfa, 11386L),
    verifier("recap abonné sans facture", recapVide,
      RecapAnnuel("Aminata SARR", 0, (1 to 12).toList, 0, 0L)),
    // pipeline (parties A et B requises)
    verifier("pipeline Aminata : 2 factures", rapportAminata.factures.length, 2),
    verifier("pipeline Aminata : ligne 44, deux anomalies", genresLigne44,
      Set(TypeAnomalie.CompteurRemplace, TypeAnomalie.DoublonEcarte)),
    verifier("pipeline Aminata : facture août 546 kWh",
      rapportAminata.factures.find(_.mois == 8).map(_.montantFcfa), Some(82552L)),
    // formaterRapport
    verifier("format : ligne facture",
      formaterRapport(Rapport(List(Facture("Fatou NDIAYE", 2025, 1, 43, 5746L)), Nil, Nil, Nil))
        .contains("Fatou NDIAYE 2025-01 : 43 kWh, 5746 FCFA"), true),
    verifier("format : récapitulatif sans mois manquant",
      formaterRapport(Rapport(Nil, List(RecapAnnuel("Fatou NDIAYE", 12, Nil, 622, 81958L)), Nil, Nil))
        .contains("Fatou NDIAYE : 12 mois, 622 kWh, 81958 FCFA, mois manquants : aucun"), true),
    verifier("format : rejet avec ligne et motif",
      formaterRapport(Rapport(Nil, Nil, Nil,
        List(Rejet(6, "Fatou NDIAYE;;19320;210", MotifRejet.DateAbsente))))
        .contains("Ligne 6 : date absente — Fatou NDIAYE;;19320;210"), true)
  )
  println(s"${resultats.count(identity)}/${resultats.length} tests OK")
