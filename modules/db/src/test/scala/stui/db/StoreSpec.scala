package stui.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.implicits.*
import io.circe.Json
import stui.core.*
import stui.shared.*

import java.time.{Instant, ZoneId}
import java.util.UUID

/** DB を使うテスト。TEST_DATABASE_URL がなければ飛ばす（例: jdbc:postgresql://localhost:54379/stui_test）。 */
class StoreSpec extends sbirds.testkit.DbSuite("stui") {

  final case class Stores(users: UserStore,
                          channels: ChannelStore,
                          messages: MessageStore,
                          search: SearchStore,
                          schedule: ScheduleStore,
                          activity: ActivityStore,
                          hooks: HookStore)

  private def withStores(name: String)(body: Stores => IO[Unit]): Unit =
    withDb(name) { xa =>
      val messages = new MessageStore(xa)
      body(Stores(
        new UserStore(xa),
        new ChannelStore(xa),
        messages,
        new SearchStore(xa, messages),
        new ScheduleStore(xa, messages),
        new ActivityStore(xa),
        new HookStore(xa, TestBox.box)
      ))
    }

  private def user(st: Stores, name: String): IO[User] = st.users.upsert(s"test:${UUID.randomUUID()}", name, None, None)

  private def uniq(prefix: String) = prefix + "-" + UUID.randomUUID().toString.take(8)

  private def post(st: Stores, c: UUID, u: UUID, text: String, root: Option[UUID] = None): IO[MessageRow] = {
    val doc = RichText.fromPlain(text)
    st.messages.insert(NewMessage(c, root, false, u, "user", "web", doc, RichText.toPlain(doc), Json.obj()))
  }

  withStores("IdP の利用者を先に登録すると候補に出て、ログインしたときに同じ利用者になる") { st =>
    val sub = s"test:${UUID.randomUUID()}"
    val name = uniq("先に登録")
    val mail = s"${UUID.randomUUID()}@example.com"
    for {
      _ <- st.users.preRegister(sub, name, Some(mail))
      _ <- st.users.preRegister(sub, "別の名前", None) // すでにあれば何もしない
      found <- st.users.list(Some(name), includeDisabled = false)
      _ = assertEquals(found.map(u => (u.name, u.email)), List((name, Some(mail))))
      u <- st.users.upsert(sub, name, Some(mail), None, emailVerified = true)
      _ = assertEquals(u.id, found.head.id)
      // Mattermost から取り込んだ同じメールアドレスの人がいれば登録せず、ログインしたときにその人を引き継ぐ
      mm <- st.users.upsert(Mattermost.SubPrefix + UUID.randomUUID(), uniq("取り込み"), Some(s"MM-$mail"), None)
      sub2 = s"test:${UUID.randomUUID()}"
      _ <- st.users.preRegister(sub2, uniq("先に登録"), Some(s"mm-$mail"))
      again <- st.users.upsert(sub2, mm.name, Some(s"mm-$mail"), None, emailVerified = true)
      _ = assertEquals(again.id, mm.id)
    } yield ()
  }

  withStores("チャンネルの作成・名前の重複・参加と未読の数") { st =>
    for {
      a <- user(st, "山田 太郎")
      b <- user(st, "佐藤 花子")
      name = uniq("開発")
      c <- st.channels.create(name, ChannelKind.Public, "トピック", "", a.id, List(b.id)).map(_.toOption.get)
      dup <- st.channels.create(name.toUpperCase, ChannelKind.Public, "", "", a.id, Nil)
      _ = assert(dup.isLeft)
      _ <- post(st, c.id, a.id, "こんにちは")
      m2 <- post(st, c.id, a.id, "二つ目")
      lb <- st.channels.listForUser(b.id).map(_.find(_.id == c.id).get)
      la <- st.channels.listForUser(a.id).map(_.find(_.id == c.id).get)
      _ = assertEquals(lb.unread, 2)
      _ = assertEquals(la.unread, 0) // 自分の投稿は未読にしない
      _ = assertEquals(la.role, Some(ChannelRole.Admin))
      _ <- st.channels.markRead(c.id, b.id, m2.seq)
      lb2 <- st.channels.get(c.id, b.id).map(_.get)
      _ = assertEquals(lb2.unread, 0)
      page <- st.messages.page(c.id, b.id, None, None, None, 50)
      _ = assertEquals(page.messages.map(m => RichText.toPlain(m.body)), List("こんにちは", "二つ目"))
    } yield ()
  }

  withStores("スレッド: 返信数・フォロー・チャンネルの一覧には出さない・削除") { st =>
    for {
      a <- user(st, "親 の人")
      b <- user(st, "返信 する人")
      c <- st.channels.create(uniq("スレッド"), ChannelKind.Public, "", "", a.id, List(b.id)).map(_.toOption.get)
      root <- post(st, c.id, a.id, "親")
      r1 <- post(st, c.id, b.id, "返信1", Some(root.id))
      _ <- post(st, c.id, b.id, "返信2", Some(root.id))
      t <- st.messages.thread(root.id, a.id).map(_.get)
      _ = assertEquals(t._1.replyCount, 2)
      _ = assertEquals(t._2.size, 2)
      _ = assertEquals(t._1.replyUsers.map(_.id), List(b.id))
      fol <- st.messages.followers(root.id)
      _ = assertEquals(fol.toSet, Set(a.id, b.id))
      page <- st.messages.page(c.id, a.id, None, None, None, 50)
      _ = assertEquals(page.messages.map(_.id), List(root.id))
      ft <- st.messages.followedThreads(a.id, 10)
      _ = assertEquals(ft.find(_._1.id == root.id).map(_._3), Some(2))
      _ <- st.messages.delete(r1.id, b.id)
      t2 <- st.messages.thread(root.id, a.id).map(_.get)
      _ = assertEquals(t2._1.replyCount, 1)
      // 返信のある親を消しても、一覧には「削除されました」として残る
      _ <- st.messages.delete(root.id, a.id)
      page2 <- st.messages.page(c.id, a.id, None, None, None, 50)
      _ = assertEquals(page2.messages.map(m => (m.id, m.deleted)), List(root.id -> true))
    } yield ()
  }

  withStores("スレッド: 親のメッセージに直近の返信（既読・未読つき）と、まだ読んでいない返信の数を付ける（自分の返信は数えない）") { st =>
    def rootOf(c: UUID, viewer: UUID, id: UUID) =
      st.messages.page(c, viewer, None, None, None, 50).map(_.messages.find(_.id == id).get)
    for {
      a <- user(st, "親 を書く人")
      b <- user(st, "返信 を書く人")
      c <- st.channels.create(uniq("最後の返信"), ChannelKind.Public, "", "", a.id, List(b.id)).map(_.toOption.get)
      root <- post(st, c.id, a.id, "親")
      _ <- post(st, c.id, b.id, "一つ目", Some(root.id))
      _ <- post(st, c.id, b.id, "二つ目の返信\n改行あり", Some(root.id))
      ra <- rootOf(c.id, a.id, root.id)
      _ = assertEquals(
        ra.recentReplies.map(r => (r.author.map(_.id), r.text, r.unread)),
        List((Some(b.id), "一つ目", true), (Some(b.id), "二つ目の返信 改行あり", true))
      )
      _ = assertEquals((ra.unreadReplies, ra.followingThread), (2, true))
      // 返信した本人には、自分の返信は未読にならない
      rb <- rootOf(c.id, b.id, root.id)
      _ = assertEquals((rb.unreadReplies, rb.recentReplies.map(_.unread)), (0, List(false, false)))
      // スレッドを読むと 0 に. その後の返信だけが未読. カードには直近の 2 件だけ
      _ <- st.messages.markThreadRead(root.channelId, root.id, a.id)
      _ <- post(st, c.id, b.id, "三つ目", Some(root.id))
      ra2 <- rootOf(c.id, a.id, root.id)
      _ = assertEquals(ra2.unreadReplies, 1)
      _ = assertEquals(ra2.recentReplies.map(r => (r.text, r.unread)), List("二つ目の返信 改行あり" -> false, "三つ目" -> true))
      // スレッドの画面の一覧（フォロー中のスレッド）の親にも、同じものが付く
      ft <- st.messages.followedThreads(a.id, 10)
      _ = assertEquals(
        ft.find(_._1.id == root.id).map(t => (t._3, t._1.recentReplies.map(_.unread))),
        Some((1, List(false, true)))
      )
      // サイドバーの「スレッド」の未読の数（未読の返信があるフォロー中のスレッド）
      n <- st.messages.unreadThreads(a.id)
      _ = assertEquals(n, 1)
      _ = assertEquals(MessageStore.preview(RichText.fromPlain("あ" * 230)), "あ" * 200 + "…")
    } yield ()
  }

  withStores("ホーム: チャンネルの最後の投稿とフォロー中のスレッドを新しい順に. 未読だけ・スレッドだけで絞る") { st =>
    for {
      a <- user(st, "ホーム A")
      b <- user(st, "ホーム B")
      c1 <- st.channels.create(uniq("ホーム1"), ChannelKind.Public, "", "", a.id, List(b.id)).map(_.toOption.get)
      c2 <- st.channels.create(uniq("ホーム2"), ChannelKind.Public, "", "", a.id, List(b.id)).map(_.toOption.get)
      _ <- post(st, c1.id, a.id, "一つ目")
      _ <- post(st, c1.id, a.id, "二つ目")
      m3 <- post(st, c1.id, b.id, "三つ目")
      root <- post(st, c2.id, a.id, "親")
      _ <- post(st, c2.id, b.id, "返信", Some(root.id))
      all <- st.messages.home(a.id, 50, unreadOnly = false, threadsOnly = false)
      mine = all.filter(i => i.channel.id == c1.id || i.channel.id == c2.id)
      // スレッドの返信がいちばん新しい. チャンネルの投稿は 2 件まで（古い順）
      _ = assertEquals(
        mine.map(i => (i.channel.id, i.root.map(_.id))),
        List((c2.id, Some(root.id)), (c2.id, None), (c1.id, None))
      )
      _ = assertEquals(mine.head.messages.map(m => RichText.toPlain(m.body)), List("返信"))
      _ = assertEquals(mine.head.unread, 1)
      _ = assertEquals(mine(2).messages.map(m => RichText.toPlain(m.body)), List("二つ目", "三つ目"))
      _ = assertEquals(mine(2).unread, 1)
      _ = assertEquals(mine(1).unread, 0) // 自分の投稿は未読にしない
      unread <- st.messages.home(a.id, 50, unreadOnly = true, threadsOnly = false)
      _ = assertEquals(
        unread.filter(i => i.channel.id == c1.id || i.channel.id == c2.id).map(_.root.map(_.id)),
        List(Some(root.id), None)
      )
      _ <- st.channels.markRead(c1.id, a.id, m3.seq)
      unread2 <- st.messages.home(a.id, 50, unreadOnly = true, threadsOnly = false)
      _ = assert(!unread2.exists(_.channel.id == c1.id))
      threads <- st.messages.home(a.id, 50, unreadOnly = false, threadsOnly = true)
      _ = assert(threads.forall(_.root.isDefined))
      _ = assert(threads.exists(_.root.exists(_.id == root.id)))
      // 参加していないチャンネルは出さない
      other <- user(st, "ホーム 別")
      no <- st.messages.home(other.id, 50, unreadOnly = false, threadsOnly = false)
      _ = assert(!no.exists(i => i.channel.id == c1.id || i.channel.id == c2.id))
    } yield ()
  }

  withStores("リアクション・ピン留め・保存") { st =>
    for {
      a <- user(st, "リアクション")
      c <- st.channels.create(uniq("リアクション"), ChannelKind.Private, "", "", a.id, Nil).map(_.toOption.get)
      m <- post(st, c.id, a.id, "いいね")
      _ <- st.messages.react(m.id, a.id, "👍", on = true)
      _ <- st.messages.react(m.id, a.id, "👍", on = true)
      _ <- st.messages.pin(m.id, a.id, on = true)
      _ <- st.messages.save(m.id, a.id, on = true)
      v <- st.messages.view(m.id, a.id).map(_.get)
      _ = assertEquals(v.reactions.map(r => r.emoji -> r.users.size), List("👍" -> 1))
      _ = assert(v.pinned && v.saved)
      pins <- st.messages.pinned(c.id, a.id)
      _ = assertEquals(pins.map(_.id), List(m.id))
      saved <- st.messages.saved(a.id, 10)
      _ = assert(saved.exists(_._1.id == m.id))
    } yield ()
  }

  withStores("DM: 同じ顔ぶれは1つ・グループ DM・自分だけの DM") { st =>
    for {
      a <- user(st, "DM A")
      b <- user(st, "DM B")
      x <- user(st, "DM C")
      d1 <- st.channels.openDm(List(a.id, b.id))
      d2 <- st.channels.openDm(List(b.id, a.id))
      _ = assertEquals(d1.id, d2.id)
      _ = assertEquals(d1.kind, ChannelKind.Dm)
      g <- st.channels.openDm(List(a.id, b.id, x.id))
      _ = assertEquals(g.kind, ChannelKind.Group)
      self <- st.channels.openDm(List(a.id))
      la <- st.channels.listForUser(a.id)
      _ = assertEquals(la.find(_.id == d1.id).map(_.dmUsers.map(_.id)), Some(List(b.id)))
      _ = assertEquals(la.find(_.id == self.id).map(_.dmUsers.map(_.id)), Some(List(a.id)))
    } yield ()
  }

  withStores("参加の変更履歴: チャンネルの作成・DM・メンバーの追加で、参加した人ごとに member.joined を残す") { st =>
    def joined(after: Long, c: UUID) = st.messages.eventsAfter(after).map(_.filter(_._2 == c).flatMap(_._3).toSet)
    for {
      a <- user(st, "参加 A")
      b <- user(st, "参加 B")
      x <- user(st, "参加 C")
      e0 <- st.messages.latestEvent
      c <- st.channels.create(uniq("参加"), ChannelKind.Public, "", "", a.id, List(b.id)).map(_.toOption.get)
      j1 <- joined(e0, c.id)
      _ = assertEquals(j1, Set(a.id, b.id))
      e1 <- st.messages.latestEvent
      added <- st.channels.addMembers(c.id, List(b.id, x.id), Some(a.id))
      _ = assertEquals(added, List(x.id))
      j2 <- joined(e1, c.id)
      _ = assertEquals(j2, Set(x.id))
      e2 <- st.messages.latestEvent
      d <- st.channels.openDm(List(a.id, b.id))
      j3 <- joined(e2, d.id)
      _ = assertEquals(j3, Set(a.id, b.id))
      e3 <- st.messages.latestEvent
      _ <- st.channels.openDm(List(b.id, a.id))
      j4 <- joined(e3, d.id)
      _ = assertEquals(j4, Set.empty[UUID])
    } yield ()
  }

  withStores("検索: 日本語の部分一致・かなの揺れ・絞り込み・見られないチャンネルは除く") { st =>
    val word = "検索" + UUID.randomUUID().toString.filter(_.isDigit).take(6)
    for {
      a <- user(st, "検索 する人")
      b <- user(st, "部外 者")
      pub <- st.channels.create(uniq("公開"), ChannelKind.Public, "", "", a.id, Nil).map(_.toOption.get)
      priv <- st.channels.create(uniq("非公開"), ChannelKind.Private, "", "", a.id, Nil).map(_.toOption.get)
      _ <- post(st, pub.id, a.id, s"サーバーの${word}について https://example.com")
      _ <- post(st, priv.id, a.id, s"ひみつの$word")
      q = SearchQuery.parse(word).toOption.get
      ra <- st.search.search(a.id, ZoneId.of("Asia/Tokyo"), q, 20, 0).map(_.toOption.get)
      rb <- st.search.search(b.id, ZoneId.of("Asia/Tokyo"), q, 20, 0).map(_.toOption.get)
      _ = assertEquals(ra._2, 2)
      _ = assertEquals(rb._2, 1)
      kana <- st.search.search(
        a.id,
        ZoneId.of("Asia/Tokyo"),
        SearchQuery.parse(s"さーばー $word").toOption.get,
        20,
        0
      ).map(_.toOption.get)
      _ = assertEquals(kana._2, 1)
      link <- st.search.search(
        a.id,
        ZoneId.of("Asia/Tokyo"),
        SearchQuery.parse(s"$word has:link").toOption.get,
        20,
        0
      ).map(_.toOption.get)
      _ = assertEquals(link._1.map(_.channel.id), List(pub.id))
      inCh <- st.search.search(
        a.id,
        ZoneId.of("Asia/Tokyo"),
        SearchQuery.parse(s"$word in:#${priv.name}").toOption.get,
        20,
        0
      ).map(_.toOption.get)
      _ = assertEquals(inCh._1.map(_.channel.id), List(priv.id))
      from <- st.search.search(
        b.id,
        ZoneId.of("Asia/Tokyo"),
        SearchQuery.parse(s"from:me $word").toOption.get,
        20,
        0
      ).map(_.toOption.get)
      _ = assertEquals(from._2, 0)
    } yield ()
  }

  withStores("リマインダー: 時刻になったものを1回だけ処理する") { st =>
    for {
      a <- user(st, "リマインド")
      _ <- st.schedule.createReminder(a.id, "会議の準備", None, Instant.now().minusSeconds(5))
      _ <- st.schedule.createReminder(a.id, "まだ先", None, Instant.now().plusSeconds(3600))
      fired <- Ref.of[IO, List[String]](Nil)
      _ <- st.schedule.processDueReminders(100)(r => IO.whenA(r.userId == a.id)(fired.update(r.text :: _)))
      _ <- st.schedule.processDueReminders(100)(r => IO.whenA(r.userId == a.id)(fired.update(r.text :: _)))
      fs <- fired.get
      _ = assertEquals(fs, List("会議の準備"))
      rs <- st.schedule.reminders(a.id, includeDone = false)
      _ = assertEquals(rs.map(r => r.text -> r.fired), List("会議の準備" -> true, "まだ先" -> false))
    } yield ()
  }

  withStores("変更履歴: 参加しているチャンネルの変更だけを返す") { st =>
    for {
      a <- user(st, "変更 A")
      b <- user(st, "変更 B")
      since <- st.messages.latestEvent
      c <- st.channels.create(uniq("変更"), ChannelKind.Private, "", "", a.id, Nil).map(_.toOption.get)
      m <- post(st, c.id, a.id, "非公開の投稿")
      ca <- st.messages.changes(a.id, since, None)
      cb <- st.messages.changes(b.id, since, None)
      _ = assert(ca.events.exists(_.messageId.contains(m.id)))
      _ = assert(!cb.events.exists(_.channelId == c.id))
    } yield ()
  }

  withStores("変更履歴: 小さい番号の変更が後からコミットされても、すき間（gaps）から読み直して返す") { st =>
    for {
      a <- user(st, "すき間 A")
      c <- st.channels.create(uniq("すき間"), ChannelKind.Private, "", "", a.id, Nil).map(_.toOption.get)
      since <- st.messages.latestEvent
      // 別のノードのトランザクション: 番号は先に取るが、コミットは後（コミットを待たせる）
      gate <- Deferred[IO, Unit]
      lateId <- Deferred[IO, Long]
      late <- doobie.WeakAsync.liftK[IO, doobie.ConnectionIO].use(lift =>
        st.messages.event(c.id, "channel.updated", None, None, Some(a.id)).flatMap(id =>
          lift(lateId.complete(id) *> gate.get).as(id)
        ).transact(xaFixture())
      ).start
      lid <- lateId.get
      eid <- st.messages.eventIO(c.id, "channel.updated", actor = Some(a.id))
      // 画面の読み位置: 後の番号は見えるが、小さい番号はまだ見えない（gaps で返る）
      c1 <- st.messages.changes(a.id, since, None)
      _ = assert(c1.events.exists(_.id == eid) && !c1.events.exists(_.id == lid))
      _ = assert(c1.latest >= eid)
      _ = assert(c1.gaps.getOrElse(Nil).contains(lid), c1.gaps)
      // ノードの配信の読み位置（GapCursor）も同じ
      evs1 <- st.messages.eventsAfter(since)
      (cur1, fresh1) = GapCursor(since).advance(evs1.map(_._1), 0L)
      _ = assert(fresh1.contains(eid) && cur1.pending.contains(lid), cur1.pending)
      _ <- gate.complete(()) *> late.joinWithNever
      // コミットされたら、送り返した gaps から読み直して返す. もう gaps には残らない
      c2 <- st.messages.changes(a.id, c1.latest, None, c1.gaps.getOrElse(Nil))
      _ = assertEquals(c2.events.map(_.id), List(lid))
      _ = assert(!c2.gaps.getOrElse(Nil).contains(lid), c2.gaps)
      evs2 <- st.messages.eventsAfter(cur1.last, cur1.pending)
      (_, fresh2) = cur1.advance(evs2.map(_._1), 1L)
      _ = assertEquals(fresh2, Set(lid))
      // 通知は直近の窓のものを読み直す
      nid <- st.activity.notify(a.id, "app", None, None, None, "t", "")
      ns <- st.activity.notifiedWithin(scala.concurrent.duration.Duration(1, "minute"))
      _ = assert(ns.contains((nid, a.id)))
    } yield ()
  }

  withStores("本文に埋め込んだ画像はメッセージに結び付け、添付の一覧には出さない") { st =>
    for {
      a <- user(st, "画像 の人")
      c <- st.channels.create(uniq("画像"), ChannelKind.Public, "", "", a.id, Nil).map(_.toOption.get)
      img <- st.messages.addAttachment(c.id, "k1", "図.png", 10, "image/png", "x", a.id).map(_.get)
      file <- st.messages.addAttachment(c.id, "k2", "資料.pdf", 10, "application/pdf", "y", a.id).map(_.get)
      doc =
        io.circe.parser.parse(s"""{"type":"doc","content":[{"type":"paragraph","content":[{"type":"text","text":"見て"}]},
              {"type":"image","attrs":{"src":"${Files.url(img.id, "図.png")}","alt":"図.png"}}]}""").toOption.get
      m <- st.messages.insert(NewMessage(
        c.id,
        None,
        false,
        a.id,
        "user",
        "web",
        doc,
        RichText.toPlain(doc),
        Json.obj(),
        List(file.id)
      ))
      v <- st.messages.view(m.id, a.id).map(_.get)
      _ = assertEquals(v.attachments.map(_.fileName), List("資料.pdf"))
      linked <- st.messages.attachment(img.id)
      _ = assertEquals(linked.flatMap(_.messageId), Some(m.id))
      _ = assert(v.html.contains("<img"))
    } yield ()
  }

  withStores("ボイスチャンネル: 入る・移る・状態・取り決め・外れる・一覧") { st =>
    val voice = new VoiceStore(xaFixture())
    for {
      a <- user(st, "ボイスA")
      b <- user(st, "ボイスB")
      c <- user(st, "ボイスC")
      v1 <-
        st.channels.create(uniq("雑談"), ChannelKind.Public, "", "", a.id, List(b.id), voice = true).map(_.toOption.get)
      v2 <- st.channels.create(uniq("会議"), ChannelKind.Private, "", "", a.id, Nil, voice = true).map(_.toOption.get)
      _ = assert(v1.voice)
      dto <- st.channels.get(v1.id, a.id)
      _ = assert(dto.exists(_.voice))
      before <- st.messages.latestEvent
      ca = UUID.randomUUID()
      cb = UUID.randomUUID()
      _ <- voice.join(ca, v1.id, a.id, muted = false, deafened = false)
      _ <- voice.join(cb, v1.id, b.id, muted = true, deafened = false)
      r1 <- voice.room(v1.id)
      _ = assertEquals(r1.members.map(_.user.id), List(a.id, b.id))
      _ = assertEquals(r1.members.map(_.muted), List(false, true))
      evs <- st.messages.eventsAfter(before)
      _ = assertEquals(evs.count(_._2 == v1.id), 2)
      // 同じ状態を送っても変更履歴は残さない（15秒ごとの送信）. 変われば残す
      e1 <- st.messages.latestEvent
      ok <- voice.update(cb, b.id, muted = true, deafened = false, sharing = false)
      e2 <- st.messages.latestEvent
      _ = assert(ok)
      _ = assertEquals(e2, e1)
      _ <- voice.update(cb, b.id, muted = true, deafened = false, sharing = true)
      e3 <- st.messages.latestEvent
      _ = assert(e3 > e2)
      // 他人の接続は変えられない
      ng <- voice.update(cb, a.id, muted = false, deafened = false, sharing = false)
      _ = assert(!ng)
      // 取り決めは同じチャンネルの相手にだけ送れる
      sent <- voice.signal(ca, cb, """{"candidate":null}""")
      self <- voice.signal(ca, ca, "{}")
      sigs <- voice.recentSignals(15, Some(b.id))
      _ = assert(sent)
      _ = assert(!self)
      _ = assertEquals(sigs.map(r => (r.toConn, r.fromConn, r.data)), List((cb, ca, """{"candidate":null}""")))
      // A が別のチャンネルに移ると、前の接続は外れる
      ca2 = UUID.randomUUID()
      old <- voice.join(ca2, v2.id, a.id, muted = false, deafened = false)
      _ = assertEquals(old, Some(v1.id))
      gone <- voice.conn(ca)
      _ = assertEquals(gone, None)
      cross <- voice.signal(ca2, cb, "{}")
      _ = assert(!cross)
      // 一覧: 参加しているチャンネルだけ（C はどちらのメンバーでもない. 公開チャンネルは watch で見られる）
      ra <- voice.roomsFor(a.id, None)
      _ = assertEquals(ra.map(_.channelId).toSet, Set(v1.id, v2.id))
      rc <- voice.roomsFor(c.id, None)
      _ = assert(!rc.exists(r => r.channelId == v1.id || r.channelId == v2.id))
      rw <- voice.roomsFor(c.id, Some(v1.id))
      _ = assertEquals(rw.find(_.channelId == v1.id).map(_.members.map(_.user.id)), Some(List(b.id)))
      // 状態が届かなくなった接続は外す
      n <- voice.expire(java.time.Instant.now().plusSeconds(60))
      _ = assert(n >= 2)
      r2 <- voice.room(v1.id)
      _ = assertEquals(r2.members, Nil)
      left <- voice.leave(ca2, a.id)
      _ = assertEquals(left, None)
    } yield ()
  }
}
