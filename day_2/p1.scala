val input = "yrogyrrgyorvgoyoogyygvgoyggggyovogogggryygyggyygvygoorgrovvvrgrgggyoryygovogoogggyygooyyrgoyogroryooogggorgrooygvgooooggvoyogvvrooygyggyygyovoyrryogvrgrrvvggrryyoyoyggoooggogyygvgygyggryggoyoyyrgvoyyyyggyvrvggygggrooogrrryrgoryyrrryyvogggogggvgoogroyyyyrgoryooyyyoogvrgroyryoyyoyrryyogooyvyoogrgygggyogyvyogoyrrgyvogyggorvvvgyorogyvrrgrgogyovryggyvvyvygroryvyrygogvgvvgggrygroogoogrgogyrvyvogrvyogrgyrgggyyroorygoorygyoygoorygrvrogrrggrrvryoggrvyovgrooyoogoryryrroryggogyygoovyyggrrggvyggrrrorgrrvgovrgrrgyryyoyvogyyrggvygoroogvgvyvgvvyogoyrrygyygyrogyogggoyvyooryorovyoggovrooovgyyooyryooyygyygoyvyrrogrggyoroorvgogogyrovvooorgyyrrgvggooryyrrrorogroogvoroyovroggogogygrygooggryogvrgggryyvyooooryrgyyrrorrgrogvrgyrogyoryyvogvovogvoooroorrygrvogyorogyooyroyggrogygvgryrororvgygyygyrgyvryrrgryyyyvgrvoyryvggyooyyvvyroyygvgggoryyrrgoyrvovyryggoroygvyrogoyogvvoygrgvvrggovggrgogggogooorggogygvvyrgvgvyrgrgyoggyvgvyooooggooroyooyyvgrovrgyyoyoovrygvogyorrgoggyyyvgyyyvvoyoyrovyyrvygrogooogyyyrrvygogrvgyoooyygvgoygoyrrggroyvgggggygoggro"

val inputs = List(
    ("roygbv", 11),
    ("vbgyor", 30),
    ("vvvvvv",  35)
)

val position_map = "roygbv".zipWithIndex.toMap

case class Acc(current: Int, distance: Int)


def increment(pos: Acc, next: Char): Acc =
    println(s"start ${pos}")
    val next_idx = position_map(next)
    val distance = 
        if (next_idx == pos.current) 6
        else if (next_idx > pos.current) next_idx - pos.current
        else 6 - (pos.current - next_idx)
    val new_pos = Acc(next_idx, pos.distance + distance)
    println(s"end ${new_pos}")
    return new_pos

def calculate(input: String): Int =
    val initial_pos = Acc(position_map('r'), 0)
    println(initial_pos)
    input.foldLeft(initial_pos)(increment).distance

@main def run(): Unit =
    inputs.foreach(x => println(s"${x} => ${calculate(x._1)}"))
    println()
    println(calculate(input))
