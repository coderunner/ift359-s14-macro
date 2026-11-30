package logo

import DSL.*
import LogoMacros.optimiser

/*
 * Commande pour inspecter l'arbre syntaxique reecrit par le compilateur
 * apres expansion de la macro (phase postInlining) :
 *
 *   scala-cli clean . && scala-cli compile . --scalac-option -Xprint:postInlining
 */
object Main:
  def main(args: Array[String]): Unit =
    // Programme Logo avec instructions redondantes et code mort :
    // - repeter(0, avancer(100)) -> eliminé à la compilation
    // - avancer(0), tournerDroite(0), tournerGauche(0) -> eliminés à la compilation
    // - repeter(1, ...) -> déballé et optimisé recursivement
    val dessinOptimise: InstructionLogo = optimiser(sequence(
        baisserCrayon,
        avancer(0),
        repeter(0, avancer(100)),
        repeter(
          1,
          sequence(
            tournerDroite(0),
            repeter(
              4,
              sequence(
                avancer(50),
                avancer(0),
                tournerDroite(90),
                tournerGauche(0)
              )
            )
          )
        ),
        leverCrayon
      ))

    // Decommenter la ligne ci-dessous pour observer l'erreur de compilation declenchee par report.errorAndAbort :
    // val erreurCompilation = optimiser(repeter(-3, avancer(10)))

    println("=== AST optimise a la compilation ===")
    println(dessinOptimise)

    println("\n=== Execution du programme Logo ===")
    val tortueFinale = executer(dessinOptimise)
    println(f"\nEtat final de la tortue : x=${tortueFinale.x}%.2f, y=${tortueFinale.y}%.2f, cap=${tortueFinale.capDeg}%.1f deg, crayonBaisse=${tortueFinale.crayonBaisse}")
