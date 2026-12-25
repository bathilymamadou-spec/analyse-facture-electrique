import java.nio.file.Files

class EntreesTest extends munit.FunSuite:

  // ----- lireFichier -----

  test("lireFichier : fichier normal, on obtient ses lignes") {
    //Fichier temporaire de deux lignes
    val fichier = Files.createTempFile("releves", ".csv")
    Files.writeString(fichier, "ligne 1\nligne 2")
    assertEquals(lireFichier(fichier.toString), Right(List("ligne 1", "ligne 2")))
  }

  test("lireFichier : fichier absent, on obtient un message") {
    val attendu = Left("Impossible de lire le fichier : absent.csv")
    assertEquals(lireFichier("absent.csv"), attendu)
  }

  test("lireFichier : cas limite, fichier vide") {
    val fichier = Files.createTempFile("vide", ".csv")
    assertEquals(lireFichier(fichier.toString), Right(Nil))
  }
