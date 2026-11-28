import app.dsl.*
import app.syntax.MusicFile

// * alias for repeat
// przy copy musi byc some(notes)
//package as source in error log
// cos nie tak z velocity pry zmienianiu velocity jak w bassVerse6

val verseDuration = 8

object Music extends MusicFile {

  def play: Section = verse
    ++ all

  override def bpm = Some(80)

  val verse = Section(
    BassVerse6.baseVerse,
    Drums9.drumsVerse,
    Enrichment4.enrich,
    LeadVerse5.ld
  )

  val all = Section(
    Drums9.drums,
    Bass0.bass,
    Guitar1.guitar,
    Saw2.saw,
    Loop3.loop,
    Enrichment4.enrich
  )
}
