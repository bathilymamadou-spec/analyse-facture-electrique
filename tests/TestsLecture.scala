//> using scala 3.10.1

// Tests de la partie (a) Lecture — au moins 3 cas par fonction
// publique, dont un cas limite. Lancement :
//   scala-cli run Modeles.scala Lecture.scala TestsLecture.scala
// Chaque assert qui échoue arrête le programme avec le message du cas.

@main def testerLecture(): Unit =
  val connus = List("Fatou NDIAYE", "Ousmane FALL", "Aminata SARR")

  // --- decouperLigne ---
  assert(decouperLigne("a;b;c", ';') == List("a", "b", "c"), "découpage simple")
  assert(decouperLigne("a;;c", ';') == List("a", "", "c"), "champ vide au milieu conservé")
  assert(decouperLigne("a;b;", ';') == List("a", "b", ""), "champ vide final conservé (limite)")
  assert(decouperLigne("", ';') == List(""), "ligne vide = un champ vide (limite)")
  assert(decouperLigne("2025-08-31", '-') == List("2025", "08", "31"), "autre séparateur")

  // --- validerLigne : cas valide ---
  assert(
    validerLigne(2, "Fatou NDIAYE;2025-01-31;10234;43", connus) ==
      Right(Releve(2, "Fatou NDIAYE", 2025, 1, 10234, 43)),
    "ligne valide")

  // --- validerLigne : un cas par motif de rejet ---
  def motif(ligne: String): MotifRejet =
    validerLigne(9, ligne, connus) match
      case Left(rejet) => rejet.motif
      case Right(_)    => throw new AssertionError(s"ligne acceptée à tort : $ligne")

  assert(motif("Fatou NDIAYE;2025-01-31;10234") == MotifRejet.ColonneManquante, "3 colonnes")
  assert(motif("Fatou NDIAYE;2025-01-31;10234;43;x") == MotifRejet.ColonneEnTrop, "5 colonnes")
  assert(motif("Modou DIOP;2025-01-31;10234;43") == MotifRejet.AbonneInconnu, "abonné inconnu")
  assert(motif("Fatou NDIAYE;;10234;43") == MotifRejet.DateAbsente, "date absente")
  assert(motif("Fatou NDIAYE;31/01/2025;10234;43") == MotifRejet.DateInvalide, "date mauvais format")
  assert(motif("Fatou NDIAYE;2025-13-01;10234;43") == MotifRejet.DateInvalide, "mois 13")
  assert(motif("Fatou NDIAYE;2025-02-29;10234;43") == MotifRejet.DateInvalide,
         "29 février 2025, non bissextile (limite)")
  assert(motif("Fatou NDIAYE;2025-01-31;;43") == MotifRejet.IndexAbsent, "index absent")
  assert(motif("Fatou NDIAYE;2025-01-31;abc;43") == MotifRejet.IndexNonNumerique, "index texte")
  assert(motif("Fatou NDIAYE;2025-01-31;-5;43") == MotifRejet.IndexNonNumerique, "index négatif")
  assert(motif("Fatou NDIAYE;2025-01-31;10234;") == MotifRejet.ConsommationNonNumerique,
         "consommation absente")
  assert(motif("Fatou NDIAYE;2025-01-31;10234;beaucoup") == MotifRejet.ConsommationNonNumerique,
         "consommation texte")
  assert(motif("Fatou NDIAYE;2025-01-31;10234;-3") == MotifRejet.ConsommationNegative,
         "consommation négative")

  // --- validerLigne : limites acceptées ---
  assert(validerLigne(3, "Aminata SARR;2024-02-29;0;0", connus).isRight,
         "29 février 2024 bissextile, index et consommation à zéro (limite)")
  assert(motif("Fatou NDIAYE;2025-13-01;abc;beaucoup") == MotifRejet.DateInvalide,
         "premier défaut seulement : la date avant l'index")

  // --- lireReleves ---
  val fichier = List(
    "abonne;date;index;consommation",
    "Fatou NDIAYE;2025-01-31;10234;43",
    "",
    "Modou DIOP;2025-01-31;10234;43",
    "Ousmane FALL;2025-01-31;5210;137"
  )
  val resultat = lireReleves(fichier, connus)
  assert(resultat.releves.map(_.numeroLigne) == List(2, 5),
         "en-tête et ligne vide ignorés, numéros = positions dans le fichier")
  assert(resultat.rejets == List(Rejet(4, "Modou DIOP;2025-01-31;10234;43",
                                      MotifRejet.AbonneInconnu)),
         "un rejet, avec son contenu d'origine")
  assert(lireReleves(Nil, connus) == ResultatLecture(Nil, Nil), "fichier vide (limite)")
  assert(lireReleves(List("abonne;date;index;consommation"), connus) ==
           ResultatLecture(Nil, Nil), "en-tête seul (limite)")

  println("Tests Lecture : tous verts.")
