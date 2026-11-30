//> using scala 3.3.4

package logo

case class Tortue(
    x: Double = 0.0,
    y: Double = 0.0,
    capDeg: Double = 0.0,
    crayonBaisse: Boolean = false
)

enum InstructionLogo:
  case Avancer(distance: Int)
  case TournerDroite(degres: Int)
  case TournerGauche(degres: Int)
  case Crayon(baisse: Boolean)
  case Repeter(fois: Int, corps: InstructionLogo)
  case Sequence(liste: List[InstructionLogo])

object DSL:
  import InstructionLogo.*

  def avancer(distance: Int): InstructionLogo      = Avancer(distance)
  def tournerDroite(degres: Int): InstructionLogo  = TournerDroite(degres)
  def tournerGauche(degres: Int): InstructionLogo  = TournerGauche(degres)
  def leverCrayon: InstructionLogo                 = Crayon(false)
  def baisserCrayon: InstructionLogo               = Crayon(true)
  def repeter(fois: Int, corps: InstructionLogo): InstructionLogo = Repeter(fois, corps)
  def sequence(instructions: InstructionLogo*): InstructionLogo   = Sequence(instructions.toList)

  def executer(prog: InstructionLogo, t: Tortue = Tortue()): Tortue =
    prog match
      case Avancer(distance) =>
        val rad = math.toRadians(t.capDeg)
        val nx  = t.x + distance * math.sin(rad)
        val ny  = t.y + distance * math.cos(rad)
        if t.crayonBaisse then
          println(f"Segment trace : (${t.x}%.2f, ${t.y}%.2f) -> ($nx%.2f, $ny%.2f)")
        t.copy(x = nx, y = ny)

      case TournerDroite(degres) =>
        t.copy(capDeg = (t.capDeg + degres) % 360.0)

      case TournerGauche(degres) =>
        val nouveauCap = (t.capDeg - degres) % 360.0
        t.copy(capDeg = if nouveauCap < 0 then nouveauCap + 360.0 else nouveauCap)

      case Crayon(baisse) =>
        t.copy(crayonBaisse = baisse)

      case Repeter(fois, corps) =>
        (0 until fois).foldLeft(t)((etatCourant, _) => executer(corps, etatCourant))

      case Sequence(liste) =>
        liste.foldLeft(t)((etatCourant, instr) => executer(instr, etatCourant))
