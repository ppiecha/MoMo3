import app.dsl.{*, given}

object BassVerse6 {
  given TrackSet = TrackSet(Channel6, instrument(1, 4))

  val baseVerse = steps(
    16,
    notes = (c1 * 15 ++ (gs0 * 1 ++ gs0 * 1 ++ gs0 * 1 ++ gs0 * 1).repeat(4) ++ c1 * 1)
      .repeat(4)
      .transpose(12),
    velocity = velocity(30, 60, 60, 60).repeat(32)
  )
}
