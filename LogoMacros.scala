package logo

import scala.quoted.*
import InstructionLogo.*

object LogoMacros:

  /**
   * Point d'entrée de la macro d'optimisation exécutée à la compilation.
   *
   * - `inline def` + `inline prog` : demande au compilateur d'inliner l'appel et de passer
   *   l'arbre syntaxique (AST) exact de l'argument `prog` plutôt que de l'évaluer au runtime.
   * - `'prog` (Quote / Citation) : transforme l'expression `prog: InstructionLogo`
   *   en son arbre syntaxique typé `Expr[InstructionLogo]` manipulable à la compilation.
   * - `${ ... }` (Splice / Épissure) : évalue `optimiserMacro('prog)` pendant la compilation
   *   et réinjecte l'arbre optimisé `Expr[InstructionLogo]` résultant sous forme de code Scala
   *   directement au site d'appel.
   */
  inline def optimiser(inline prog: InstructionLogo): InstructionLogo =
    ${ optimiserMacro('prog) }

  def optimiserMacro(expr: Expr[InstructionLogo])(using quotes: Quotes): Expr[InstructionLogo] =
    import quotes.reflect.*

    // val astBrut: String = Printer.TreeStructure.show(expr.asTerm)
    // report.info(s"AST du compilateur :\n$astBrut", expr)

    def estVide(e: Expr[InstructionLogo]): Boolean =
      e match
        case '{ Sequence(Nil) } | '{ Sequence(List()) } => true
        case _                                          => false

    // Traduit les appels simples aux constructeurs ergonomiques `DSL.*` vers les cas de l'ADT `InstructionLogo.*`
    def normaliser(e: Expr[InstructionLogo]): Expr[InstructionLogo] =
      e.asTerm.underlyingArgument.asExprOf[InstructionLogo] match
        case '{ DSL.avancer($d) }                  => '{ Avancer($d) }
        case '{ DSL.tournerDroite($d) }            => '{ TournerDroite($d) }
        case '{ DSL.tournerGauche($d) }            => '{ TournerGauche($d) }
        case '{ DSL.leverCrayon }                  => '{ Crayon(false) }
        case '{ DSL.baisserCrayon }                => '{ Crayon(true) }
        case '{ DSL.repeter($n, $c) }              => '{ Repeter($n, $c) }
        case '{ DSL.sequence(${ Varargs(is) }*) }  => '{ Sequence(List(${ Varargs(is) }*)) }
        case autre                                 => autre

    def optimiserSequence(instrs: Seq[Expr[InstructionLogo]]): Expr[InstructionLogo] =
      val instrsOpt = instrs.map(loop).filterNot(estVide)
      if instrsOpt.isEmpty then '{ Sequence(Nil) }
      else '{ Sequence(${ Expr.ofList(instrsOpt) }) }

    def loop(e: Expr[InstructionLogo]): Expr[InstructionLogo] =
      normaliser(e) match
        // Validation à la compilation : répétition négative interdite
        case '{ Repeter(${ Expr(n) }, $_) } if n < 0 =>
          report.errorAndAbort(s"Repeter invalide : le nombre de repetitions ne peut pas etre negatif ($n).", e)

        // Élimination du code inutile
        case '{ Avancer(0) }       => '{ Sequence(Nil) }
        case '{ TournerDroite(0) } => '{ Sequence(Nil) }
        case '{ TournerGauche(0) } => '{ Sequence(Nil) }
        case '{ Repeter(0, $_) }   => '{ Sequence(Nil) }

        // Simplification : Repeter(1, corps) -> optimiserMacro(corps)
        case '{ Repeter(1, $corps) } =>
          loop(corps)

        // Récursion : Repeter(n, corps) -> Repeter(n, optimiserMacro(corps))
        case '{ Repeter($n, $corps) } =>
          val corpsOpt = loop(corps)
          if estVide(corpsOpt) then '{ Sequence(Nil) }
          else '{ Repeter($n, $corpsOpt) }

        // Récursion sur sequence(...) / Sequence(List(...)) et filtrage des Sequence(Nil)
        case '{ DSL.sequence(${ Varargs(instrs) }*) } =>
          optimiserSequence(instrs)

        case '{ Sequence(List(${ Varargs(instrs) }*)) } =>
          optimiserSequence(instrs)

        case autre =>
          autre

    loop(expr)
