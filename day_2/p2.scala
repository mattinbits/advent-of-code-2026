

val input = "yrogyrrgyorvgoyoogyygvgoyggggyovogogggryygyggyygvygoorgrovvvrgrgggyoryygovogoogggyygooyyrgoyogroryooogggorgrooygvgooooggvoyogvvrooygyggyygyovoyrryogvrgrrvvggrryyoyoyggoooggogyygvgygyggryggoyoyyrgvoyyyyggyvrvggygggrooogrrryrgoryyrrryyvogggogggvgoogroyyyyrgoryooyyyoogvrgroyryoyyoyrryyogooyvyoogrgygggyogyvyogoyrrgyvogyggorvvvgyorogyvrrgrgogyovryggyvvyvygroryvyrygogvgvvgggrygroogoogrgogyrvyvogrvyogrgyrgggyyroorygoorygyoygoorygrvrogrrggrrvryoggrvyovgrooyoogoryryrroryggogyygoovyyggrrggvyggrrrorgrrvgovrgrrgyryyoyvogyyrggvygoroogvgvyvgvvyogoyrrygyygyrogyogggoyvyooryorovyoggovrooovgyyooyryooyygyygoyvyrrogrggyoroorvgogogyrovvooorgyyrrgvggooryyrrrorogroogvoroyovroggogogygrygooggryogvrgggryyvyooooryrgyyrrorrgrogvrgyrogyoryyvogvovogvoooroorrygrvogyorogyooyroyggrogygvgryrororvgygyygyrgyvryrrgryyyyvgrvoyryvggyooyyvvyroyygvgggoryyrrgoyrvovyryggoroygvyrogoyogvvoygrgvvrggovggrgogggogooorggogygvvyrgvgvyrgrgyoggyvgvyooooggooroyooyyvgrovrgyyoyoovrygvogyorrgoggyyyvgyyyvvoyoyrovyyrvygrogooogyyyrrvygogrvgyoooyygvgoygoyrrggroyvgggggygoggro"

val d2p2_examples = List(
    ("vrvbvg", 33),
    ("groovyyoyo", 55),
    ("roygbvroygbvroygbv", 103),
    ("rybryb", 32)
)

val initial_counts = Map(
    "r" -> 0,
    "o" -> 0,
    "y" -> 0,
    "g" -> 0,
    "b" -> 0,
    "v" -> 0
)

val pos_map = "roygbv".zipWithIndex.toMap


def alt(prev_idx: Int, state: Map[Int, Int], total: Int): Int =
    val distances = (1 to 6).toList.reverse
    val furthest_distance = distances.find(x => {
        val y = (prev_idx + x) % 6
        state.getOrElse(y, 0) > 0
    })
    furthest_distance match {
        case None => total
        case Some(fd) => 
            val furthest_idx = (prev_idx + fd) % 6
            val new_total = total + fd + ((state(furthest_idx) - 1) * 6)
            alt(furthest_idx, state - furthest_idx, new_total)
    }
    

def calculate_next(distance: Int, idx: Int, state: Map[Int, Int], total: Int): Int =
    val new_total = total + distance + ((state(idx) - 1) * 6)
    val next_distance = (1 to 5).toList.reverse.find(x => {
        val y = (idx + x) % 6
        state.getOrElse(y, 0) > 0
    })
    next_distance match {
        case Some(nd) => 
            val next_idx = (idx + nd) % 6
            calculate_next(nd, next_idx, state - idx, new_total)
        case None => total
    }


def compute(inp: String): Int =
    val counts = inp.foldLeft(Map[Int, Int]())((acc, c) => {
        val idx = pos_map.get(c).get
        val cur_count = acc.getOrElse(idx, 0)
        acc + ((idx, cur_count + 1))
    })
    println(counts)
    alt(0, counts, 0)


@main def d2p2(): Unit =
    d2p2_examples.foreach(x => {
        println(s"${x} -> ${compute(x._1)}")
    })
    println(compute(input))

