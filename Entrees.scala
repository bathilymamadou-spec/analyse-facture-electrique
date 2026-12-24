import java.io.FileNotFoundException
import java.nio.charset.CharacterCodingException
import scala.io.Source
import scala.util.Using

// Bords impurs : les seules fonctions du programme qui lisent un fichier ou affichent.

// Lit toutes les lignes du fichier, en-tête compris.
// Un fichier illisible ne fait pas planter le programme : il donne un Left avec le motif.
// Using ferme le fichier dans tous les cas, même en cas d'erreur.
def lireFichier(chemin: String): Either[String, List[String]] =
  Using(Source.fromFile(chemin, "UTF-8"))(source => source.getLines().toList)
    .toEither
    .left.map {
      case _: FileNotFoundException    => s"Fichier introuvable ou inaccessible : $chemin"
      case _: CharacterCodingException => s"Le fichier n'est pas encodé en UTF-8 : $chemin"
      case erreur                      => s"Lecture impossible de $chemin : ${erreur.getMessage}"
    }

// Barème de la séance 1 et abonnés du fichier fourni.
// Un mois est anormal à partir de 2 fois la médiane de l'abonné.
val parametresReels: Parametres = Parametres(
  abonnesConnus = List("Fatou NDIAYE", "Ousmane FALL", "Aminata SARR"),
  annee = 2025,
  bareme = Bareme(
    tranches = List(Tranche(0, 90), Tranche(50, 110), Tranche(150, 135)),
    redevanceFixeFcfa = 1000,
    tvaPourcent = 18),
  facteurAnomalie = 2.0)

// Point d'entrée : lit, délègue tout le calcul aux fonctions pures, puis affiche.
@main def lancer(chemin: String): Unit =
  lireFichier(chemin) match
    case Left(erreur) => Console.err.println(erreur)
    case Right(lignes) =>
      val lecture = lireReleves(lignes, parametresReels.abonnesConnus)
      val rapport = produireRapport(lecture, parametresReels)
      formaterRapport(rapport).foreach(ligne => println(ligne))
