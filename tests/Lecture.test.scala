// Tests de la partie (a) Lecture : au moins 3 cas par fonction publique, dont un cas limite

class LectureTest extends munit.FunSuite:

  val connus = List("Fatou NDIAYE", "Ousmane FALL", "Aminata SARR")

  // ----- decouperLigne -----

  test("decouperLigne : découpage simple") {
    assertEquals(decouperLigne("a;b;c", ';'), List("a", "b", "c"))
  }

  test("decouperLigne : champ vide au milieu conservé") {
    assertEquals(decouperLigne("a;;c", ';'), List("a", "", "c"))
  }

  test("decouperLigne : cas limite, champ vide final conservé") {
    assertEquals(decouperLigne("a;b;", ';'), List("a", "b", ""))
  }

  test("decouperLigne : cas limite, une ligne vide donne un champ vide") {
    assertEquals(decouperLigne("", ';'), List(""))
  }

  test("decouperLigne : autre séparateur") {
    assertEquals(decouperLigne("2025-08-31", '-'), List("2025", "08", "31"))
  }

  // ----- validerLigne : lignes acceptées -----

  test("validerLigne : ligne valide") {
    val attendu = Right(Releve(2, "Fatou NDIAYE", 2025, 1, 10234, 43))
    assertEquals(validerLigne(2, "Fatou NDIAYE;2025-01-31;10234;43", connus), attendu)
  }

  test("validerLigne : les espaces autour des champs sont ignorés") {
    val attendu = Right(Releve(2, "Fatou NDIAYE", 2025, 1, 10234, 43))
    assertEquals(validerLigne(2, " Fatou NDIAYE ; 2025-01-31 ; 10234 ; 43 ", connus), attendu)
  }

  test("validerLigne : cas limite, 29 février 2024, index et consommation à zéro") {
    val attendu = Right(Releve(3, "Aminata SARR", 2024, 2, 0, 0))
    assertEquals(validerLigne(3, "Aminata SARR;2024-02-29;0;0", connus), attendu)
  }

  test("validerLigne : cas limite, 2000 est bissextile") {
    val attendu = Right(Releve(3, "Aminata SARR", 2000, 2, 10, 5))
    assertEquals(validerLigne(3, "Aminata SARR;2000-02-29;10;5", connus), attendu)
  }

  // ----- validerLigne : lignes rejetées -----

  // Motif du rejet, ou None si la ligne est acceptée
  def motif(ligne: String): Option[MotifRejet] =
    validerLigne(9, ligne, connus) match
      case Left(rejet) => Some(rejet.motif)
      case Right(_)    => None

  test("validerLigne : le rejet garde le numéro et la ligne d'origine") {
    val ligne = "Fatou NDIAYE; ;19320;210"
    assertEquals(validerLigne(6, ligne, connus), Left(Rejet(6, ligne, MotifRejet.DateAbsente)))
  }

  test("validerLigne : colonne manquante") {
    assertEquals(motif("Fatou NDIAYE;2025-01-31;10234"), Some(MotifRejet.ColonneManquante))
  }

  test("validerLigne : colonne en trop") {
    assertEquals(motif("Fatou NDIAYE;2025-01-31;10234;43;x"), Some(MotifRejet.ColonneEnTrop))
  }

  test("validerLigne : abonné inconnu") {
    assertEquals(motif("Modou DIOP;2025-01-31;10234;43"), Some(MotifRejet.AbonneInconnu))
  }

  test("validerLigne : date absente") {
    assertEquals(motif("Fatou NDIAYE;;10234;43"), Some(MotifRejet.DateAbsente))
  }

  test("validerLigne : date au mauvais format") {
    assertEquals(motif("Fatou NDIAYE;31/01/2025;10234;43"), Some(MotifRejet.DateInvalide))
  }

  test("validerLigne : cas limite, mois 0 et mois 13") {
    assertEquals(motif("Fatou NDIAYE;2025-00-01;10234;43"), Some(MotifRejet.DateInvalide))
    assertEquals(motif("Fatou NDIAYE;2025-13-01;10234;43"), Some(MotifRejet.DateInvalide))
  }

  test("validerLigne : cas limite, jour 0 et 31 avril") {
    assertEquals(motif("Fatou NDIAYE;2025-04-00;10234;43"), Some(MotifRejet.DateInvalide))
    assertEquals(motif("Fatou NDIAYE;2025-04-31;10234;43"), Some(MotifRejet.DateInvalide))
  }

  test("validerLigne : cas limite, pas de 29 février en 2025 ni en 1900") {
    assertEquals(motif("Fatou NDIAYE;2025-02-29;10234;43"), Some(MotifRejet.DateInvalide))
    assertEquals(motif("Fatou NDIAYE;1900-02-29;10234;43"), Some(MotifRejet.DateInvalide))
  }

  test("validerLigne : index absent") {
    assertEquals(motif("Fatou NDIAYE;2025-01-31;;43"), Some(MotifRejet.IndexAbsent))
  }

  test("validerLigne : index non numérique") {
    assertEquals(motif("Fatou NDIAYE;2025-01-31;abc;43"), Some(MotifRejet.IndexNonNumerique))
  }

  test("validerLigne : index négatif") {
    assertEquals(motif("Fatou NDIAYE;2025-01-31;-5;43"), Some(MotifRejet.IndexNonNumerique))
  }

  test("validerLigne : consommation absente") {
    assertEquals(motif("Fatou NDIAYE;2025-01-31;10234;"), Some(MotifRejet.ConsommationNonNumerique))
  }

  test("validerLigne : consommation non numérique") {
    assertEquals(motif("Fatou NDIAYE;2025-01-31;10234;beaucoup"), Some(MotifRejet.ConsommationNonNumerique))
  }

  test("validerLigne : consommation négative") {
    assertEquals(motif("Fatou NDIAYE;2025-01-31;10234;-3"), Some(MotifRejet.ConsommationNegative))
  }

  test("validerLigne : plusieurs défauts, seul le premier est donné") {
    assertEquals(motif("Fatou NDIAYE;2025-13-01;abc;beaucoup"), Some(MotifRejet.DateInvalide))
  }

  // ----- lireReleves -----

  test("validerLigne : cas limite, un signe + dans la date est refusé") {
    val ligne = "Fatou NDIAYE;2025-+1-05;10234;43"
    assertEquals(validerLigne(2, ligne, connus), Left(Rejet(2, ligne, MotifRejet.DateInvalide)))
  }

  test("lireReleves : en-tête et ligne vide ignorés, numéros du fichier gardés") {
    val lignes = List(
      "abonne;date;index;consommation",
      "Fatou NDIAYE;2025-01-31;10234;43",
      "",
      "Modou DIOP;2025-01-31;10234;43",
      "Ousmane FALL;2025-01-31;5210;137")
    val attendu = ResultatLecture(
      List(Releve(2, "Fatou NDIAYE", 2025, 1, 10234, 43), Releve(5, "Ousmane FALL", 2025, 1, 5210, 137)),
      List(Rejet(4, "Modou DIOP;2025-01-31;10234;43", MotifRejet.AbonneInconnu)))
    assertEquals(lireReleves(lignes, connus), attendu)
  }

  test("lireReleves : les huit lignes à problème du fichier fourni") {
    val lignes = List(
      "Fatou NDIAYE;;19320;210",
      "Fatou NDIAYE;2025-13-05;21050;abc",
      "Ousmane FALL;2025-04-05;;118",
      "Ousmane FALL;2025-09-05;33120;-45",
      "Aminata SARR;2025-02-05;41000",
      "Aminata SARR;2025-05-05;44210;198;supplement",
      "Aminata SARR;2025-08-05;0;205",
      "Modou DIOP;2025-01-05;5000;60")
    val resultat = lireReleves(lignes, connus)
    // La remise à zéro (ligne 7) est une ligne valide : elle sera signalée comme anomalie
    assertEquals(resultat.releves, List(Releve(7, "Aminata SARR", 2025, 8, 0, 205)))
    assertEquals(resultat.rejets.map(rejet => (rejet.numeroLigne, rejet.motif)), List(
      (1, MotifRejet.DateAbsente),
      (2, MotifRejet.DateInvalide),
      (3, MotifRejet.IndexAbsent),
      (4, MotifRejet.ConsommationNegative),
      (5, MotifRejet.ColonneManquante),
      (6, MotifRejet.ColonneEnTrop),
      (8, MotifRejet.AbonneInconnu)))
  }

  test("lireReleves : cas limite, fichier vide") {
    assertEquals(lireReleves(Nil, connus), ResultatLecture(Nil, Nil))
  }

  test("lireReleves : cas limite, en-tête seul") {
    assertEquals(lireReleves(List("abonne;date;index;consommation"), connus), ResultatLecture(Nil, Nil))
  }
