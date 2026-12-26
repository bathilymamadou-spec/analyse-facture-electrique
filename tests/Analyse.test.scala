// Tests de la partie (c) Analyse : au moins 3 cas par fonction publique, dont un cas limite

class AnalyseTest extends munit.FunSuite:

  // Relevé de Fatou en 2025, l'index ne sert pas dans la plupart des tests
  def releveFatou(mois: Int, consommation: Int, ligne: Int, index: Int = 0): Releve =
    Releve(ligne, "Fatou NDIAYE", 2025, mois, index, consommation)

  // Consommations 2025 de Fatou dans le fichier fourni : médiane 45,5 et août à 117
  val fatou2025 = List(
    releveFatou(1, 43, 2), releveFatou(2, 50, 3), releveFatou(3, 42, 4),
    releveFatou(4, 39, 5), releveFatou(5, 42, 7), releveFatou(6, 54, 8),
    releveFatou(7, 42, 9, 28464), releveFatou(8, 117, 10, 28581), releveFatou(9, 53, 11),
    releveFatou(10, 42, 12), releveFatou(11, 48, 13), releveFatou(12, 50, 14))

  // ----- detecterConsommationsAnormales -----

  test("detecterConsommationsAnormales : seul le mois d'août de Fatou est anormal") {
    val attendu = Anomalie("Fatou NDIAYE", 2025, 8, TypeAnomalie.ConsommationElevee, 10,
      "117 kWh = 2,57 × la médiane 45,5 ; confirmé par l'index : consommation réellement anormale")
    assertEquals(detecterConsommationsAnormales(fatou2025, 2.0), List(attendu))
  }

  test("detecterConsommationsAnormales : l'index n'avance pas autant que la consommation") {
    val releves = List(releveFatou(1, 10, 2, 100), releveFatou(2, 10, 3, 110), releveFatou(3, 50, 4, 115))
    val anomalies = detecterConsommationsAnormales(releves, 2.0)
    assertEquals(anomalies.map(anomalie => anomalie.explication), List(
      "50 kWh = 5,00 × la médiane 10,0 ; non confirmé par l'index (écart de 5) : compteur ou relevé à contrôler"))
  }

  test("detecterConsommationsAnormales : avec un facteur 3, aucune anomalie") {
    assertEquals(detecterConsommationsAnormales(fatou2025, 3.0), Nil)
  }

  test("detecterConsommationsAnormales : chaque abonné est comparé à sa propre médiane") {
    // 210 kWh est normal pour Aminata, même si c'est beaucoup pour Fatou
    val aminata = List(
      Releve(29, "Aminata SARR", 2025, 1, 0, 210),
      Releve(31, "Aminata SARR", 2025, 2, 0, 210))
    val anomalies = detecterConsommationsAnormales(fatou2025 ++ aminata, 2.0)
    assertEquals(anomalies.map(anomalie => anomalie.numeroLigne), List(10))
  }

  test("detecterConsommationsAnormales : cas limite, consommation égale au seuil") {
    // Médiane 10, facteur 2 : le seuil est 20, et 20 est déjà anormal
    val releves = List(releveFatou(1, 10, 2), releveFatou(2, 10, 3), releveFatou(3, 20, 4))
    val anomalies = detecterConsommationsAnormales(releves, 2.0)
    assertEquals(anomalies.map(anomalie => anomalie.numeroLigne), List(4))
  }

  test("detecterConsommationsAnormales : cas limite, médiane nulle") {
    val releves = List(releveFatou(1, 0, 2), releveFatou(2, 0, 3), releveFatou(3, 50, 4))
    assertEquals(detecterConsommationsAnormales(releves, 2.0), Nil)
  }

  test("detecterConsommationsAnormales : cas limite, liste vide") {
    assertEquals(detecterConsommationsAnormales(Nil, 2.0), Nil)
  }

  // ----- recapitulerAbonne -----

  val factures = List(
    Facture("Fatou NDIAYE", 2025, 1, 43, 5746L),
    Facture("Fatou NDIAYE", 2025, 3, 42, 5640L),
    Facture("Ousmane FALL", 2025, 1, 137, 17782L))

  test("recapitulerAbonne : deux mois, les factures des autres abonnés sont ignorées") {
    val attendu = RecapAnnuel("Fatou NDIAYE", 2, List(2, 4, 5, 6, 7, 8, 9, 10, 11, 12), 85, 11386L)
    assertEquals(recapitulerAbonne("Fatou NDIAYE", 2025, factures), attendu)
  }

  test("recapitulerAbonne : les factures d'une autre année sont ignorées") {
    val avec2024 = Facture("Ousmane FALL", 2024, 2, 100, 12980L) :: factures
    val attendu = RecapAnnuel("Ousmane FALL", 1, (2 to 12).toList, 137, 17782L)
    assertEquals(recapitulerAbonne("Ousmane FALL", 2025, avec2024), attendu)
  }

  test("recapitulerAbonne : cas limite, année complète, aucun mois manquant") {
    val douzeMois = (1 to 12).toList.map(mois => Facture("Fatou NDIAYE", 2025, mois, 10, 2000L))
    val attendu = RecapAnnuel("Fatou NDIAYE", 12, Nil, 120, 24000L)
    assertEquals(recapitulerAbonne("Fatou NDIAYE", 2025, douzeMois), attendu)
  }

  test("recapitulerAbonne : cas limite, abonné sans facture") {
    val attendu = RecapAnnuel("Aminata SARR", 0, (1 to 12).toList, 0, 0L)
    assertEquals(recapitulerAbonne("Aminata SARR", 2025, factures), attendu)
  }

  // ----- produireRapport -----

  // Aminata : juillet, août, et le doublon d'août avec l'index remis à 0 (ligne 44)
  val juillet = Releve(37, "Aminata SARR", 2025, 7, 30394, 224)
  val aout = Releve(38, "Aminata SARR", 2025, 8, 30940, 546)
  val aoutBis = Releve(44, "Aminata SARR", 2025, 8, 0, 205)

  test("produireRapport : le doublon n'est pas facturé") {
    val rapport = produireRapport(ResultatLecture(List(juillet, aout, aoutBis), Nil), parametresReels)
    assertEquals(rapport.factures, List(
      Facture("Aminata SARR", 2025, 7, 224, 31258L),
      Facture("Aminata SARR", 2025, 8, 546, 82552L)))
  }

  test("produireRapport : la ligne 44 est un compteur remplacé et un doublon") {
    val rapport = produireRapport(ResultatLecture(List(juillet, aout, aoutBis), Nil), parametresReels)
    val genres = rapport.anomalies.filter(anomalie => anomalie.numeroLigne == 44).map(anomalie => anomalie.genre)
    assertEquals(genres, List(TypeAnomalie.CompteurRemplace, TypeAnomalie.DoublonEcarte))
  }

  test("produireRapport : un relevé d'une autre année n'est pas facturé") {
    val juillet2024 = Releve(50, "Aminata SARR", 2024, 7, 20000, 200)
    val rapport = produireRapport(ResultatLecture(List(juillet2024, juillet), Nil), parametresReels)
    assertEquals(rapport.factures, List(Facture("Aminata SARR", 2025, 7, 224, 31258L)))
  }

  test("produireRapport : les rejets de la lecture sont transmis") {
    val rejets = List(Rejet(6, "Fatou NDIAYE;;19320;210", MotifRejet.DateAbsente))
    assertEquals(produireRapport(ResultatLecture(Nil, rejets), parametresReels).rejets, rejets)
  }

  test("produireRapport : cas limite, aucun relevé, un récapitulatif vide par abonné") {
    val tousLesMois = (1 to 12).toList
    val attendu = Rapport(Nil, List(
      RecapAnnuel("Fatou NDIAYE", 0, tousLesMois, 0, 0L),
      RecapAnnuel("Ousmane FALL", 0, tousLesMois, 0, 0L),
      RecapAnnuel("Aminata SARR", 0, tousLesMois, 0, 0L)), Nil, Nil)
    assertEquals(produireRapport(ResultatLecture(Nil, Nil), parametresReels), attendu)
  }

  // ----- formaterRapport -----

  test("formaterRapport : ligne de facture") {
    val rapport = Rapport(List(Facture("Fatou NDIAYE", 2025, 1, 43, 5746L)), Nil, Nil, Nil)
    assert(formaterRapport(rapport).contains("Fatou NDIAYE 2025-01 : 43 kWh, 5746 FCFA"))
  }

  test("formaterRapport : récapitulatif avec des mois manquants") {
    val rapport = Rapport(Nil, List(RecapAnnuel("Fatou NDIAYE", 10, List(2, 4), 530, 70000L)), Nil, Nil)
    assert(formaterRapport(rapport).contains(
      "Fatou NDIAYE : 10 mois, 530 kWh, 70000 FCFA, mois manquants : 2, 4"))
  }

  test("formaterRapport : récapitulatif sans mois manquant") {
    val rapport = Rapport(Nil, List(RecapAnnuel("Fatou NDIAYE", 12, Nil, 622, 81958L)), Nil, Nil)
    assert(formaterRapport(rapport).contains(
      "Fatou NDIAYE : 12 mois, 622 kWh, 81958 FCFA, mois manquants : aucun"))
  }

  test("formaterRapport : anomalie avec sa ligne et son explication") {
    val anomalie = Anomalie("Aminata SARR", 2025, 8, TypeAnomalie.CompteurRemplace, 44,
      "l'index passe de 30940 à 0")
    assert(formaterRapport(Rapport(Nil, Nil, List(anomalie), Nil)).contains(
      "Aminata SARR 2025-08 (ligne 44) : index remis à zéro (compteur remplacé) — l'index passe de 30940 à 0"))
  }

  test("formaterRapport : rejet avec sa ligne et son motif") {
    val rejet = Rejet(6, "Fatou NDIAYE;;19320;210", MotifRejet.DateAbsente)
    assert(formaterRapport(Rapport(Nil, Nil, Nil, List(rejet))).contains(
      "Ligne 6 : date absente — Fatou NDIAYE;;19320;210"))
  }

  test("formaterRapport : cas limite, rapport vide, il reste les quatre titres") {
    assertEquals(formaterRapport(Rapport(Nil, Nil, Nil, Nil)),
      List("Factures", "Récapitulatifs", "Anomalies", "Rejets"))
  }
