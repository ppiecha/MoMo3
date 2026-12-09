import app.domain.Track.note
import app.dsl.{*, given}

object Drums9 {
  given TrackSet = TrackSet(Channel9, instrument(PercussionKit.ElectronicKit))

  lazy val drums = drums2.repeat(2)

  val drums2 = steps(
    8,
    notes = note((57, bd), hhp) ++
      note((hhc, clap), hhp) ++
      note(hhp, (hhc, bd)) ++
      note((hhc, clap), hhp) ++
      note((hhc, bd), hhp) ++
      note((hhc, clap), hhp) ++
      note(hhp, (hhc, bd)) ++
      note((hhc, clap), hhp) ++
      note((hhc, bd), hhp) ++
      note((hhc, clap), hhp) ++
      note(hhp, (hhc, bd)) ++
      note((hhc, clap), hhp) ++
      note((hhc, bd), hhp) ++
      note((hhc, clap), hhp) ++
      note(hhp, (hhc, bd)) ++
      note((hhc, clap), hhp),
    velocity = velocity(60)
  )

  val drumsVerse1 = steps(
    8,
    notes = note((0, bd), 60) ++
      note((r, 40), 60) ++
      note(r, (r, bd)) ++
      note((r, 40), r) ++
      note((r, bd), r) ++
      note((r, 40), 60) ++
      note(r, (r, bd)) ++
      note((r, 40), r),
    velocity = velocity(65)
  )

  val drumsVerse = drumsVerse1.repeat(4)

}
