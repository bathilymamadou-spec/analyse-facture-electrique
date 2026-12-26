// (a) Lecture : Lecture.scala — Cheikh Ahmadou Bamba Mbow

// Conserve les champs vides, y compris en fin de ligne : "a;b;" donne List("a", "b", ""), pas List("a", "b"). Le -1 passé à split est ce qui garde le champ vide final.
def decouperLigne(ligne: String, separateur: Char): List[String] =
  ligne.split(java.util.regex.Pattern.quote(separateur.toString), -1).toList

/* Une seule raison par ligne, la première rencontrée dans l'ordre : colonnes, abonné, date, index, consommation.
Chaque champ est nettoyé (trim) avant contrôle ; le contenu d'origine, non nettoyé, est conservé dans le Rejet.*/
def validerLigne(numeroLigne: Int, ligne: String,
                 abonnesConnus: List[String]): Either[Rejet, Releve] =
  def rejet(motif: MotifRejet): Either[Rejet, Releve] =
    Left(Rejet(numeroLigne, ligne, motif))

  decouperLigne(ligne, ';').map(_.trim) match
    case champs if champs.length < 4 => rejet(MotifRejet.ColonneManquante)
    case champs if champs.length > 4 => rejet(MotifRejet.ColonneEnTrop)
    case List(abonne, date, indexTexte, consommationTexte) =>
      for
        _            <- Either.cond(abonnesConnus.contains(abonne), (),
                                   Rejet(numeroLigne, ligne, MotifRejet.AbonneInconnu))
        anneeMois    <- validerDate(numeroLigne, ligne, date)
        index        <- validerIndex(numeroLigne, ligne, indexTexte)
        consommation <- validerConsommation(numeroLigne, ligne, consommationTexte)
      yield Releve(numeroLigne, abonne, anneeMois._1, anneeMois._2, index, consommation)
    case _ => rejet(MotifRejet.ColonneManquante)

// Date au format AAAA-MM-JJ, jour existant, années bissextiles comprises. Seul le couple (année, mois) est conservé : le jour ne sert à aucun calcul.
private def validerDate(numeroLigne: Int, ligne: String,
                        date: String): Either[Rejet, (Int, Int)] =
  def invalide: Either[Rejet, (Int, Int)] =
    Left(Rejet(numeroLigne, ligne, MotifRejet.DateInvalide))

  if date.isEmpty then
    Left(Rejet(numeroLigne, ligne, MotifRejet.DateAbsente))
  else
    decouperLigne(date, '-') match
      case List(a, m, j)
          if a.length == 4 && m.length == 2 && j.length == 2 &&
             date.forall(c => c.isDigit || c == '-') =>
        (a.toIntOption, m.toIntOption, j.toIntOption) match
          case (Some(annee), Some(mois), Some(jour))
              if mois >= 1 && mois <= 12 &&
                 jour >= 1 && jour <= joursDansMois(annee, mois) =>
            Right((annee, mois))
          case _ => invalide
      case _ => invalide

private def joursDansMois(annee: Int, mois: Int): Int =
  mois match
    case 2 =>
      val bissextile = (annee % 4 == 0 && annee % 100 != 0) || annee % 400 == 0
      if bissextile then 29 else 28
    case 4 | 6 | 9 | 11 => 30
    case _              => 31

private def validerIndex(numeroLigne: Int, ligne: String,
                         texte: String): Either[Rejet, Int] =
  if texte.isEmpty then
    Left(Rejet(numeroLigne, ligne, MotifRejet.IndexAbsent))
  else
    texte.toIntOption match
      case Some(index) if index >= 0 => Right(index)
      case _ => Left(Rejet(numeroLigne, ligne, MotifRejet.IndexNonNumerique))

private def validerConsommation(numeroLigne: Int, ligne: String,
                                texte: String): Either[Rejet, Int] =
  texte.toIntOption match
    case Some(consommation) if consommation >= 0 => Right(consommation)
    case Some(_) =>
      Left(Rejet(numeroLigne, ligne, MotifRejet.ConsommationNegative))
    case None =>
      Left(Rejet(numeroLigne, ligne, MotifRejet.ConsommationNonNumerique))
    
// La première ligne est l'en-tête, ignorée si elle vaut exactement « abonne;date;index;consommation ». numeroLigne = position dans le fichier
def lireReleves(lignes: List[String],
                abonnesConnus: List[String]): ResultatLecture =
  val lignesNumerotees = lignes.zipWithIndex.map((ligne, i) => (i + 1, ligne))
  val donnees = lignesNumerotees.filterNot { (numero, ligne) =>
    ligne.trim.isEmpty ||
    (numero == 1 && ligne.trim == "abonne;date;index;consommation")
  }
  val resultats = donnees.map((numero, ligne) => validerLigne(numero, ligne, abonnesConnus))
  ResultatLecture(
    releves = resultats.collect { case Right(releve) => releve },
    rejets  = resultats.collect { case Left(rejet)   => rejet }
  )