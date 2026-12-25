package stui.web

import io.github.ondeoma.scalactive.components.ComponentManager.*
import org.scalajs.dom
import stui.shared.*

import java.util.UUID
import scala.concurrent.Future
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js
import scala.util.{Failure, Success, Try}

/** 初めから入っている通知音. */
final case class ChimeSound(id: String, label: String, notes: List[Note])

/**
 * 通知音: 新しい通知が届いたら、開いている画面から音を鳴らす（個人設定でオンにした端末だけ. 既定はオフ）.
 * プッシュ通知の音は OS とブラウザに任せていて、組み合わせによっては鳴らない（macOS など）ため、画面の側で鳴らす.
 * オン・オフ・どの音にするか・音量は端末ごと、登録した音声はサーバーに覚える.
 * ブラウザは、ページを開いてから一度も操作していない画面には音を鳴らさせない（最初に押した・打ったときに使えるようにする）.
 */
object Chime {

  /** 登録した音声の id（choice の値）. */
  val Custom = "custom"

  val sounds: List[ChimeSound] = List(
    ChimeSound(
      "chirp",
      "🐤 ぴよぴよ",
      List(
        Note(2100, 0, 0.11, Some(3300), 0.16),
        Note(2700, 0.13, 0.09, Some(2200), 0.12),
        Note(2200, 0.32, 0.11, Some(3500), 0.16),
        Note(2900, 0.45, 0.14, Some(2300), 0.12)
      )
    ),
    ChimeSound(
      "drop",
      "💧 ぽこぽこ",
      List(
        Note(380, 0, 0.13, Some(880), 0.3),
        Note(520, 0.14, 0.13, Some(1180), 0.28),
        Note(700, 0.28, 0.2, Some(1560), 0.24)
      )
    ),
    ChimeSound(
      "twinkle",
      "✨ きらりん",
      List(1318.51, 1567.98, 2093.0, 2637.02).zipWithIndex.map((f, i) =>
        Note(f, i * 0.08, 0.5, None, 0.14, "triangle")
      )
    )
  )

  val on: RV[Boolean] = RV(Prefs.get("chime", "off") == "on")

  /** 鳴らす音（sounds の id か Custom）. */
  val choice: RV[String] = RV(Prefs.get("chime.sound", sounds.head.id))

  /** 音量（0〜100）. */
  val volume: RV[Int] = RV(Prefs.get("chime.volume", "70").toIntOption.filter(v => v >= 0 && v <= 100).getOrElse(70))

  /** 登録した音声. */
  val custom: RV[Option[NotifySoundDto]] = RV(None)

  def setOn(v: Boolean): Unit = { on := v; Prefs.set("chime", if (v) "on" else "off"); if (v) preview() }

  /** 音を選んで、試しに鳴らす. */
  def choose(id: String): Unit = { choice := id; Prefs.set("chime.sound", id); preview() }

  def setVolume(v: Int): Unit = { volume := v; Prefs.set("chime.volume", v.toString) }

  // ---------------------------------------------------------------- 鳴らす

  private lazy val ctx: Option[js.Dynamic] = Try {
    val w = dom.window.asInstanceOf[js.Dynamic]
    js.Dynamic.newInstance(if (js.isUndefined(w.AudioContext)) w.webkitAudioContext else w.AudioContext)()
  }.toOption

  /** 音を鳴らせる状態にする. まだ操作されていない画面では、2 秒待っても使えなければ諦める（後から急に鳴らさない）. */
  private def ready(): Future[js.Dynamic] = ctx match {
    case None => Future.failed(new Exception("このブラウザでは音を鳴らせません"))
    case Some(c) if c.state.asInstanceOf[String] == "running" => Future.successful(c)
    case Some(c) =>
      val t = js.Date.now()
      c.resume().asInstanceOf[js.Promise[js.Any]].toFuture.flatMap(_ =>
        if (c.state.asInstanceOf[String] == "running" && js.Date.now() - t < 2000) Future.successful(c)
        else Future.failed(new Exception("音を鳴らせませんでした"))
      )
  }

  /** 読み込んだ音声（URL は登録し直すたびに変わる）. */
  private var decoded: Option[(String, js.Dynamic)] = None

  private def decode(c: js.Dynamic, data: js.typedarray.ArrayBuffer): Future[js.Dynamic] =
    c.decodeAudioData(data).asInstanceOf[js.Promise[js.Dynamic]].toFuture

  private def buffer(c: js.Dynamic, url: String): Future[js.Dynamic] = decoded match {
    case Some((u, b)) if u == url => Future.successful(b)
    case _ => for {
        r <- dom.fetch(url).toFuture
        _ <- if (r.ok) Future.unit else Future.failed(new Exception("登録した音声を読み込めませんでした"))
        data <- r.arrayBuffer().toFuture
        b <- decode(c, data)
      } yield { decoded = Some((url, b)); b }
  }

  private def output(c: js.Dynamic): js.Dynamic = {
    val g = c.createGain()
    g.gain.value = volume.v / 100.0
    g.connect(c.destination)
    g
  }

  private def builtin(c: js.Dynamic): Unit =
    Tones.play(c, sounds.find(_.id == choice.v).getOrElse(sounds.head).notes, Some(output(c)))

  /** 選んでいる音を鳴らす. 登録した音声を鳴らせなければ、初めから入っている音にする. */
  private def ring(c: js.Dynamic): Future[Unit] = custom.v.filter(_ => choice.v == Custom) match {
    case None => Future.fromTry(Try(builtin(c)))
    case Some(s) => buffer(c, s.url).map { b =>
        val src = c.createBufferSource()
        src.buffer = b
        src.connect(output(c))
        src.start(0, 0, NotifySound.MaxSeconds)
        ()
      }.recover { case _ => builtin(c) }
  }

  /** 試しに鳴らす. */
  def preview(): Unit = ready().flatMap(ring).failed.foreach(Toasts.error)

  /**
   * 新しい通知が届いたとき. 画面をいくつ開いていても 1 つだけが鳴らす
   * （ほかの画面が鳴らしている間は何もせず、少し遅れて気付いた画面は claim で、鳴らした通知かを確かめる）.
   */
  def notified(latest: () => Future[Option[UUID]], claim: UUID => Boolean): Unit =
    if (on.v && !MyStatus.muted)
      ready().foreach(c => alone(() => latest().foreach(_.filter(claim).foreach(_ => ring(c)))))

  private def alone(run: () => Unit): Unit = {
    val locks = dom.window.navigator.asInstanceOf[js.Dynamic].locks
    if (js.isUndefined(locks)) run()
    else {
      val held: js.Function1[js.Any, js.Any] = lock =>
        if (lock == null) null
        else {
          run()
          new js.Promise[Unit]((done, _) => { dom.window.setTimeout(() => done(()), 1500); () })
        }
      locks.request("stui.chime", js.Dynamic.literal(ifAvailable = true), held)
    }
  }

  /** 起動時に 1 回: 画面を押した・打ったときに、音を鳴らせる状態にしておく. */
  def install(): Unit = {
    List("pointerdown", "keydown").foreach(t =>
      dom.document.addEventListener(t, (_: dom.Event) => if (on.v) ready().failed.foreach(_ => ()), useCapture = true)
    )
    watch(Store.me)((_, m) => if (m.isDefined && on.v && choice.v == Custom) load())
  }

  // ---------------------------------------------------------------- 音声の登録

  /** 登録した音声を読む. */
  def load(): Unit = Api.get[Option[NotifySoundDto]]("/api/me/notify-sound").foreach(custom := _)

  /** 音声を登録する（前のものと差し替える）. 長さは、読み込んで確かめてから送る. */
  def upload(f: dom.File): Future[Unit] =
    if (f.size > NotifySound.MaxBytes) Future.failed(new Exception("音声のファイルは 1MB までです"))
    else for {
      c <- ready()
      data <- f.asInstanceOf[js.Dynamic].arrayBuffer().asInstanceOf[js.Promise[js.typedarray.ArrayBuffer]].toFuture
      b <- decode(c, data).transform {
        case Success(b) => Success(b)
        case Failure(_) => Failure(new Exception("音声として読み込めませんでした（MP3・WAV・OGG・M4A を選んでください）"))
      }
      _ <- if (b.duration.asInstanceOf[Double] <= NotifySound.MaxSeconds + 0.1) Future.unit
      else Future.failed(new Exception(s"音声は ${NotifySound.MaxSeconds} 秒までです"))
      s <- Api.postFile[NotifySoundDto]("/api/me/notify-sound", f, f.name)
    } yield { custom := Some(s); choose(Custom) }

  /** 登録した音声を消す（選んでいたら、初めの音に戻す）. */
  def remove(): Future[Unit] = Api.delete("/api/me/notify-sound").map { _ =>
    custom := None
    decoded = None
    if (choice.v == Custom) { choice := sounds.head.id; Prefs.set("chime.sound", choice.v) }
  }
}
