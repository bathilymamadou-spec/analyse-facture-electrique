//> using test.dep org.scalameta::munit:1.1.0

class FacturationTest extends munit.FunSuite:

  // Barème de la séance 1
  val bareme = Bareme(List(Tranche(0, 90), Tranche(50, 110), Tranche(150, 135)), 1000, 18)

  // ----- calculerMontant -----

  test("calculerMontant : consommation dans la première tranche") {
    assertEquals(calculerMontant(40, bareme), 5428L)
  }

  test("calculerMontant : consommation sur les trois tranches") {
    assertEquals(calculerMontant(200, bareme), 27435L)
  }

  test("calculerMontant : cas limite, une consommation nulle paie la redevance") {
    assertEquals(calculerMontant(0, bareme), 1180L)
  }

  test("calculerMontant : cas limite, exactement 50 et 150 kWh, les bornes des tranches") {
    assertEquals(calculerMontant(50, bareme), 6490L)
    assertEquals(calculerMontant(51, bareme), 6619L)
    assertEquals(calculerMontant(150, bareme), 19470L)
    assertEquals(calculerMontant(151, bareme), 19629L)
  }

  //Relevés utilisés dans les tests suivants
  val juillet = Releve(37, "Aminata SARR", 2025, 7, 30394, 224)
  val aout = Releve(38, "Aminata SARR", 2025, 8, 30940, 546)
  val aoutBis = Releve(44, "Aminata SARR", 2025, 8, 0, 205)

  // ----- facturer -----

  test("facturer : facture de janvier de Fatou") {
    val releve = Releve(2, "Fatou NDIAYE", 2025, 1, 28195, 43)
    val attendu = Facture("Fatou NDIAYE", 2025, 1, 43, 5746L)
    assertEquals(facturer(releve, bareme), attendu)
  }

  test("facturer : facture d'août de Fatou, sur deux tranches") {
    val releve = Releve(10, "Fatou NDIAYE", 2025, 8, 28581, 117)
    val attendu = Facture("Fatou NDIAYE", 2025, 8, 117, 15186L)
    assertEquals(facturer(releve, bareme), attendu)
  }

  test("facturer : cas limite, consommation nulle") {
    val releve = Releve(2, "Fatou NDIAYE", 2025, 1, 28195, 0)
    val attendu = Facture("Fatou NDIAYE", 2025, 1, 0, 1180L)
    assertEquals(facturer(releve, bareme), attendu)
  }

  // ----- retirerDoublons -----

  test("retirerDoublons : aucun doublon, on garde tout") {
    val releves = List(juillet, aout)
    assertEquals(retirerDoublons(releves), (List(juillet, aout), Nil))
  }

  test("retirerDoublons : un doublon, on garde la première ligne") {
    val releves = List(juillet, aout, aoutBis)
    assertEquals(retirerDoublons(releves), (List(juillet, aout), List(aoutBis)))
  }

  test("retirerDoublons : cas limite, liste vide") {
    assertEquals(retirerDoublons(Nil), (Nil, Nil))
  }

  // ----- detecterRemisesAZero -----

  test("detecterRemisesAZero : l'index augmente, aucune anomalie") {
    val releves = List(juillet, aout)
    assertEquals(detecterRemisesAZero(releves), Nil)
  }

  test("detecterRemisesAZero : l'index retombe à 0, une anomalie") {
    val releves = List(juillet, aout, aoutBis)
    val attendu = Anomalie("Aminata SARR", 2025, 8, TypeAnomalie.CompteurRemplace, 44,
      "l'index passe de 30940 à 0")
    assertEquals(detecterRemisesAZero(releves), List(attendu))
  }

  test("detecterRemisesAZero : cas limite, liste vide") {
    assertEquals(detecterRemisesAZero(Nil), Nil)
  }

  test("detecterRemisesAZero : cas limite, index inchangé, aucune anomalie") {
    val sansConsommation = Releve(38, "Aminata SARR", 2025, 8, 30394, 0)
    assertEquals(detecterRemisesAZero(List(juillet, sansConsommation)), Nil)
  }
