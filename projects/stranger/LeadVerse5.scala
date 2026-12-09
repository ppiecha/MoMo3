import app.dsl.{*, given}

object LeadVerse5 {
  given TrackSet = TrackSet(Channel5, instrument(0, 28))

  lazy val ld: Track = ld1.repeat(4)

  val ld1 = steps(
    16,
    notes = note(
      r,
      as,
      as,
      r,
      c5,
      r,
      r,
      r,
      r,
      r,
      as,
      r,
      c5,
      r,
      r,
      r
    ) ++
      note(r).repeat(8) ++
      note(r).repeat(8),
    velocity = velocity(40)
  )
    .transpose(-24)
}
