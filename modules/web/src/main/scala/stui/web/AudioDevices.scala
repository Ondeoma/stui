package stui.web

import io.github.ondeoma.scalactive.components.ComponentManager.*
import org.scalajs.dom

import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.util.Try

/**
 * 通話に使うマイク・スピーカーの一覧と、選んだもの（空ならブラウザの既定）. 機器の ID はブラウザごとに違うので、この端末にだけ記憶する.
 * マイクを許可するまでは、ブラウザが機器の名前を教えない（named が false）. 通話への反映は Voice が行う.
 */
object AudioDevices {

  private val MicKey = "voice.mic"
  private val SpeakerKey = "voice.speaker"

  /** 選んだ機器の ID（空なら既定）. */
  val mic: RV[String] = RV(Prefs.get(MicKey, ""))
  val speaker: RV[String] = RV(Prefs.get(SpeakerKey, ""))

  /** つながっている機器（既定は含まない）. */
  private val mics: RV[List[Opt]] = RV(Nil)
  private val speakers: RV[List[Opt]] = RV(Nil)

  /** 機器の名前が分かるか（マイクを許可した後）. */
  val named: RV[Boolean] = RV(false)

  /** 選択肢（既定と、つながっている機器. 選んだ機器が外れていれば、その旨も出す）. */
  def micOptions: CRV[List[Opt]] = options(mics, mic)
  def speakerOptions: CRV[List[Opt]] = options(speakers, speaker)

  private def options(list: RV[List[Opt]], chosen: RV[String]): CRV[List[Opt]] = computed {
    val ds = list.v
    val gone = Option.when(chosen.v.nonEmpty && !ds.exists(_.value == chosen.v))(
      Opt(chosen.v, "前に選んだ機器（つながっていないため、既定を使います）")
    )
    Opt("", "既定（パソコンの設定に合わせる）") :: ds ++ gone
  }

  private def mediaDevices: js.Dynamic = dom.window.navigator.asInstanceOf[js.Dynamic].mediaDevices

  def available: Boolean = !js.isUndefined(mediaDevices) && !js.isUndefined(mediaDevices.getUserMedia)

  /** 音を出す機器を選べるブラウザか. */
  val canPickSpeaker: Boolean =
    Try(!js.isUndefined(js.Dynamic.global.HTMLMediaElement.prototype.setSinkId)).getOrElse(false)

  /** 記憶しているマイク（mic は選択欄が先に書き換えるので、選び直す前の値はこちらで見る）. */
  def savedMic: String = Prefs.get(MicKey, "")

  def rememberMic(id: String): Unit = { mic := id; Prefs.set(MicKey, id) }
  def rememberSpeaker(id: String): Unit = { speaker := id; Prefs.set(SpeakerKey, id) }

  /** 音を出す先（選んだ機器が外れていれば既定）. */
  def sinkId: String = if (named.v && !speakers.v.exists(_.value == speaker.v)) "" else speaker.v

  /** マイクを開く. strict なら選んだ機器だけ（使えなければ失敗）、そうでなければ、外れていれば既定を使う. */
  def openMic(id: String, strict: Boolean): Future[js.Dynamic] = {
    val audio = js.Dynamic.literal(echoCancellation = true, noiseSuppression = true, autoGainControl = true)
    if (id.nonEmpty)
      audio.deviceId = if (strict) js.Dynamic.literal(exact = id) else js.Dynamic.literal(ideal = id)
    mediaDevices.getUserMedia(js.Dynamic.literal(audio = audio, video = false))
      .asInstanceOf[js.Promise[js.Dynamic]].toFuture
      .map { s => refresh(); s }
  }

  /** 機器の名前を出すために、マイクの許可を求める（開いたマイクはすぐ閉じる）. */
  def allow(): Unit = openMic("", strict = false).onComplete {
    case scala.util.Success(s) => s.getTracks().asInstanceOf[js.Array[js.Dynamic]].foreach(_.stop())
    case scala.util.Failure(e) => Toasts.show(s"マイクを使えません: ${reason(e)}", error = true)
  }

  /** 失敗の理由（よくあるものは日本語にする）. */
  def reason(e: Throwable): String = e match {
    case js.JavaScriptException(x) if x != null =>
      val d = x.asInstanceOf[js.Dynamic]
      s"${d.name}" match {
        case "NotAllowedError" => "ブラウザか OS で、マイクの使用が許可されていません"
        case "NotFoundError" | "OverconstrainedError" => "機器が見つかりません"
        case "NotReadableError" => "機器を開けません（ほかのアプリが使っているか、OS で許可されていません）"
        case _ => s"${d.message}"
      }
    case _ => Option(e.getMessage).getOrElse(e.toString)
  }

  /** 一覧を読み直す. */
  def refresh(): Future[Unit] =
    if (!available) Future.unit
    else
      mediaDevices.enumerateDevices().asInstanceOf[js.Promise[js.Array[js.Dynamic]]].toFuture.map { ds =>
        def of(kind: String): List[Opt] = ds.toList.filter(d => s"${d.kind}" == kind)
          .map(d => Opt(s"${d.deviceId}", s"${d.label}"))
          // 「既定」「通信用の既定」は、いちばん上の「既定」と重なるので出さない
          .filter(o => o.value.nonEmpty && o.label.nonEmpty && o.value != "default" && o.value != "communications")
        mics := of("audioinput")
        speakers := of("audiooutput")
        named := mics.v.nonEmpty || speakers.v.nonEmpty
      }.recover { case e => dom.console.warn(s"voice: enumerateDevices failed: $e") }

  /** 機器の抜き差し（一覧を読み直してから f）. */
  def onChange(f: () => Unit): Unit = if (available) {
    val h: js.Function1[js.Any, Unit] = _ => refresh().foreach(_ => f())
    mediaDevices.addEventListener("devicechange", h)
  }
}
