package stui.web

import scala.scalajs.js

/**
 * 合成する音の 1 つ. at 秒後に freq（Hz）で始め、length 秒かけて消える. to があれば、その高さまで滑らかに動かす.
 * gain は大きさ、wave は波の形（sine・triangle など）.
 */
final case class Note(freq: Double,
                      at: Double,
                      length: Double,
                      to: Option[Double] = None,
                      gain: Double = 0.08,
                      wave: String = "sine")

/** Web Audio で音を合成して鳴らす（ボイスチャンネルの入退室の音・通知音）. */
object Tones {

  /** ctx（AudioContext）で鳴らす. out は音の出口（音量を変えるときなど. 無ければスピーカー）. */
  def play(ctx: js.Dynamic, notes: List[Note], out: Option[js.Dynamic] = None): Unit = {
    val t0 = ctx.currentTime.asInstanceOf[Double]
    notes.foreach { n =>
      val o = ctx.createOscillator()
      val g = ctx.createGain()
      val st = t0 + n.at
      o.`type` = n.wave
      o.frequency.setValueAtTime(n.freq, st)
      n.to.foreach(f => o.frequency.exponentialRampToValueAtTime(f, st + n.length * 0.7))
      g.gain.setValueAtTime(0.0001, st)
      g.gain.exponentialRampToValueAtTime(n.gain, st + math.min(0.02, n.length / 4))
      g.gain.exponentialRampToValueAtTime(0.0001, st + n.length)
      o.connect(g)
      g.connect(out.getOrElse(ctx.destination))
      o.start(st)
      o.stop(st + n.length + 0.02)
    }
  }
}
