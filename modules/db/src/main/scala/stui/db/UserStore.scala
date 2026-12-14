package stui.db

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import stui.core.*
import stui.shared.*

import java.time.Instant
import java.util.UUID

/** ユーザー・グループ・セッション・ログイン途中の状態・APIキー。 */
final class UserStore(xa: Transactor[IO]) extends TxStore(xa) {

  private val userCols = fr"u.id, u.sub, u.name, u.email, u.avatar_url, u.is_admin, u.disabled, u.timezone, u.is_bot"

  // ---------------------------------------------------------------- ユーザー

  /**
   * ログイン時に作成・更新する。timezone は新しく作るときだけ使う（既定のタイムゾーン。あとは本人が個人設定で変える）。
   * Mattermost から取り込んだユーザー（まだ誰もログインしていない）に同じメールアドレスの人がいれば、その人のアカウントとして引き継ぐ。
   * 引き継ぐのは、IdP がメールアドレスを確かめ済み（emailVerified）のときだけ（未確認のメールアドレスで他人の履歴を取れないように）。
   * ログインできた（IdP が使ってよいと判断した）ので、IdP で止めた印は外す（管理者が付けた disabled は変えない）。
   */
  def upsert(sub: String,
             name: String,
             email: Option[String],
             avatar: Option[String],
             timezone: String = "Asia/Tokyo",
             emailVerified: Boolean = false): IO[User] = tx(
    email.filter(_ => emailVerified && !sub.startsWith(Mattermost.SubPrefix)).traverse_ { e =>
      sql"""update app_user set sub = $sub where id = (
              select id from app_user where sub like ${Mattermost.SubPrefix +
          "%"} and lower(email) = lower($e) and not is_bot
              order by created_at limit 1)
            and not exists(select 1 from app_user where sub = $sub)""".update.run
    } *>
      sql"""insert into app_user (id, sub, name, email, email_verified, avatar_url, timezone, last_login_at)
          values (${UUID.randomUUID()}, $sub, $name, $email, ${emailVerified &&
        email.isDefined}, $avatar, $timezone, now())
          on conflict (sub) do update set name = excluded.name, email = excluded.email,
            email_verified = excluded.email_verified,
            avatar_url = case when app_user.avatar_key is not null then app_user.avatar_url else excluded.avatar_url end,
            last_login_at = now(), idp_revoked_at = null, idp_revoked_reason = null
          returning id, sub, name, email, avatar_url, is_admin, disabled, timezone, is_bot""".query[User].unique
  )

  /**
   * まだログインしたことのない IdP の利用者を、メンション・チャンネルのメンバーなどの候補に出せるよう先に登録する（すでにあれば何もしない）。
   * ログインしたときに upsert が名前・アイコン・最後のログインを入れる。IdP（sruru）が返すのは確かめ済みのメールアドレスだけなので、
   * あれば email_verified にする（Mattermost の取り込みで、ログイン後と同じくメールアドレスで履歴を結び付けられるように）。
   * Mattermost から取り込んだ同じメールアドレスの人（まだ誰もログインしていない）がいれば登録しない
   * （その人が候補に出て、ログインしたときに upsert がその人のアカウントとして引き継ぐ）。
   */
  def preRegister(sub: String, name: String, email: Option[String]): IO[Unit] = tx(
    sql"""insert into app_user (id, sub, name, email, email_verified)
          select ${UUID.randomUUID()}, $sub, $name, $email, ${email.isDefined}
          where not exists(select 1 from app_user where sub like ${Mattermost.SubPrefix + "%"}
                             and lower(email) = lower($email) and not is_bot)
          on conflict (sub) do nothing""".update.run
  ).void

  /** ボット（Webhook・連携サービス・リマインダーの発言者）。sub は bot:<名前>。なければ作る。 */
  def bot(sub: String, name: String, avatar: Option[String] = None): IO[User] = tx(
    sql"""insert into app_user (id, sub, name, avatar_url, is_bot) values (${UUID.randomUUID()}, $sub, $name, $avatar, true)
          on conflict (sub) do update set name = excluded.name, avatar_url = coalesce(excluded.avatar_url, app_user.avatar_url)
          returning id, sub, name, email, avatar_url, is_admin, disabled, timezone, is_bot""".query[User].unique
  )

  // ---------------------------------------------------------------- エージェント専用アカウント（管理画面で作る）

  /** エージェント専用アカウントを作る（ボットの一種。メールなし。ログインはできない）。 */
  def createAgent(name: String): IO[User] = bot(AgentAccounts.newSub(), name)

  /** エージェント専用アカウント（ほかのユーザー・ボットは None）。 */
  def findAgent(id: UUID): IO[Option[User]] = find(id).map(_.filter(u => AgentAccounts.isAgent(u.sub)))

  /** エージェント専用アカウントの一覧（APIキー（取り消したものも）と参加しているチャンネルつき）。 */
  def agents: IO[List[AgentDto]] = tx(
    for {
      us <-
        sql"select id, name, disabled, created_at from app_user where sub like ${AgentAccounts.SubLike} order by lower(name), created_at"
          .query[(UUID, String, Boolean, Instant)].to[List]
      ids = us.map(_._1).toArray
      ks <-
        sql"""select user_id, id, name, prefix, scopes, created_at, last_used_at, expires_at, revoked_at is not null from api_key
                  where user_id = any($ids) order by created_at desc""".query[(UUID, AgentKeyDto)].to[List]
      cs <- sql"""select cm.user_id, c.id, c.name, c.kind from channel_member cm join channel c on c.id = cm.channel_id
                  where cm.user_id = any($ids) and c.kind in ('public', 'private') order by lower(c.name)""".query[(
        UUID,
        ChannelBrief
      )].to[List]
    } yield {
      val keysOf = ks.groupMap(_._1)(_._2)
      val chsOf = cs.groupMap(_._1)(_._2)
      us.map((id, n, d, at) => AgentDto(id, n, d, at, keysOf.getOrElse(id, Nil), chsOf.getOrElse(id, Nil)))
    }
  )

  def find(id: UUID): IO[Option[User]] = tx(findC(id))

  def findC(id: UUID): ConnectionIO[Option[User]] =
    (fr"select" ++ userCols ++ fr"from app_user u where u.id = $id").query[User].option

  /** 使える人（管理者が無効にしていない・IdP で止めていない）だけ. セッション・APIキー・連携のトークンで使う. */
  private def activeC(id: UUID): ConnectionIO[Option[User]] =
    (fr"select" ++ userCols ++ fr"from app_user u where u.id = $id and" ++ UserStore.usable).query[User].option

  // ---------------------------------------------------------------- IdP で使えなくなった人（IdpUserEvents）

  /** IdP で止める・戻す SQL（sbirds-lib の IdpRevokeSql）. */
  private val idp = IdpRevokeSql()

  /** IdP で止める. 印を付け（最初の時刻を残す）、画面のセッションを消す. その人がいなければ何もしない. */
  def idpRevoke(sub: String, reason: String): IO[Unit] = tx(idp.revoke(sub, reason)).void

  /** IdP で戻す. IdP で止めた印だけを外す（管理者が付けた disabled は変えない）. */
  def idpRestore(sub: String): IO[Unit] = tx(idp.restore(sub)).void

  /** IdP との照らし合わせの対象（OIDC でログインした人の sub. 止めた人も含む. ボット・開発用・取り込んだだけの人は除く）. */
  def oidcSubs: IO[List[String]] =
    tx(idp.subs(List(IdpRevokeSql.DevPrefix, Mattermost.SubPrefix), Some(fr"not is_bot")))

  /** ログイン時に IdP の groups クレームで所属を置き換える。 */
  def syncGroups(userId: UUID, names: List[String]): IO[Unit] = tx {
    val ns = names.map(_.trim).filter(_.nonEmpty).distinct
    for {
      ids <- ns.traverse(n =>
        sql"""insert into user_group (id, name) values (${UUID.randomUUID()}, $n)
              on conflict (name) do update set name = excluded.name returning id""".query[UUID].unique
      )
      _ <- sql"delete from group_member where user_id = $userId".update.run
      _ <- ids.traverse_(g =>
        sql"insert into group_member (group_id, user_id) values ($g, $userId) on conflict do nothing".update.run
      )
    } yield ()
  }

  def groupsOf(userId: UUID): ConnectionIO[List[Group]] =
    sql"select g.id, g.name from user_group g join group_member m on m.group_id = g.id where m.user_id = $userId order by g.name"
      .query[Group].to[List]

  def withGroups(userId: UUID): IO[Option[(User, List[Group])]] =
    tx(activeC(userId).flatMap(_.traverse(u => groupsOf(u.id).map(u -> _))))

  /** 一覧（管理画面・メンションの候補）。q で名前を絞る。 */
  def list(q: Option[String],
           includeDisabled: Boolean,
           limit: Int = 500,
           includeBots: Boolean = false): IO[List[UserDto]] = tx {
    val where = List(
      Option.when(!includeBots)(fr"not u.is_bot"),
      q.filter(_.trim.nonEmpty).map(s =>
        fr"(u.name &@~ ${SearchQuery.phrase(s.trim)} or u.name ilike ${"%" + s.trim + "%"} or u.email ilike ${"%" +
            s.trim + "%"})"
      ),
      Option.when(!includeDisabled)(UserStore.usable)
    ).flatten
    (fr"""select u.id, u.name, u.email, u.avatar_url, u.is_admin, u.disabled, u.is_bot, u.last_login_at, u.idp_revoked_at is not null,
                 coalesce((select array_agg(g.name order by g.name) from user_group g join group_member m on m.group_id = g.id where m.user_id = u.id), '{}')
          from app_user u""" ++ Sql.whereAnd(where) ++ fr"order by u.name limit $limit")
      .query[(
        UUID,
        String,
        Option[String],
        Option[String],
        Boolean,
        Boolean,
        Boolean,
        Option[Instant],
        Boolean,
        List[String]
      )]
      .map((id, n, e, a, ad, d, b, l, r, g) => UserDto(id, n, e, a, ad, d, b, l, g, r)).to[List]
  }

  def update(id: UUID, isAdmin: Option[Boolean], disabled: Option[Boolean]): IO[Boolean] = tx {
    val sets = List(isAdmin.map(v => fr"is_admin = $v"), disabled.map(v => fr"disabled = $v")).flatten
    if sets.isEmpty then findC(id).map(_.isDefined)
    else
      for {
        n <- (fr"update app_user" ++ Sql.set(sets) ++ fr"where id = $id").update.run
        _ <- if disabled.contains(true) then sql"delete from session where user_id = $id".update.run
        else 0.pure[ConnectionIO]
      } yield n > 0
  }

  /** 画面から登録したアイコン（S3 のキー）. */
  def avatarKey(id: UUID): IO[Option[String]] =
    tx(sql"select avatar_key from app_user where id = $id".query[Option[String]].option.map(_.flatten))

  /** アイコンを登録する（key が None なら外す）. 前のキーを返す. */
  def setAvatar(id: UUID, key: Option[String], url: Option[String]): IO[Option[String]] = tx(
    for {
      old <- sql"select avatar_key from app_user where id = $id".query[Option[String]].option.map(_.flatten)
      _ <- sql"update app_user set avatar_key = $key, avatar_url = $url where id = $id".update.run
    } yield old
  )

  def updateMe(id: UUID, name: Option[String], timezone: Option[String]): IO[Unit] = tx {
    val sets =
      List(name.map(_.trim).filter(_.nonEmpty).map(v => fr"name = $v"), timezone.map(v => fr"timezone = $v")).flatten
    if sets.isEmpty then ().pure[ConnectionIO]
    else (fr"update app_user" ++ Sql.set(sets) ++ fr"where id = $id").update.run.void
  }

  /** 何人かのユーザーの短い情報（無効なユーザーも含む）。 */
  def briefs(ids: List[UUID]): ConnectionIO[List[UserBrief]] =
    sql"select id, name, avatar_url, is_bot from app_user where id = any(${ids.toArray})".query[UserBrief].to[List]

  def briefsIO(ids: List[UUID]): IO[List[UserBrief]] = tx(briefs(ids))

  def groupMembers(groupId: UUID): IO[List[UUID]] = tx(groupMemberIds(groupId))

  /** グループの人（有効なユーザーだけ. IdP で止めた人も除く）。 */
  def groupMemberIds(groupId: UUID): ConnectionIO[List[UUID]] =
    (fr"select m.user_id from group_member m join app_user u on u.id = m.user_id where m.group_id = $groupId and" ++
      UserStore.usable).query[UUID].to[List]

  def groups: IO[List[(UUID, String, Int)]] = tx(
    sql"""select g.id, g.name, count(m.user_id)::int from user_group g left join group_member m on m.group_id = g.id
          group by g.id, g.name order by g.name""".query[(UUID, String, Int)].to[List]
  )

  // ---------------------------------------------------------------- 通知の設定

  def notifyPrefs(userId: UUID): IO[List[NotifyPrefDto]] =
    tx(sql"select kind, email from notify_pref where user_id = $userId".query[(String, Boolean)].to[List]).map { rows =>
      val m = rows.toMap
      NotificationKind.all.map(k => NotifyPrefDto(k, m.getOrElse(k, true)))
    }

  def setNotifyPrefs(userId: UUID, prefs: List[NotifyPrefDto]): IO[Unit] = tx(
    prefs.filter(p => NotificationKind.all.contains(p.kind)).traverse_(p =>
      sql"""insert into notify_pref (user_id, kind, email) values ($userId, ${p.kind}, ${p.email})
            on conflict (user_id, kind) do update set email = excluded.email""".update.run
    )
  )

  // ---------------------------------------------------------------- セッション

  /** claims: ID トークンのうち要る項目だけの JSON（LoginResult.sessionClaims. OIDC でログインしたとき）. */
  def createSession(hash: Array[Byte], userId: UUID, expires: Instant, claims: Option[String] = None): IO[Unit] = tx(
    sql"insert into session (token_hash, user_id, expires_at, sso_claims) values ($hash, $userId, $expires, $claims)".update.run.void
  )

  def findSession(hash: Array[Byte], now: Instant): IO[Option[(User, List[Group])]] = tx(
    sql"select user_id from session where token_hash = $hash and expires_at > $now".query[UUID].option.flatMap {
      case None => none[(User, List[Group])].pure[ConnectionIO]
      case Some(uid) => activeC(uid).flatMap(_.traverse(u => groupsOf(u.id).map(u -> _)))
    }
  )

  /** セッションに持った IdP の項目（sso_claims. OIDC でログインしたとき. 前の版では ID トークンそのもの）. */
  def sessionClaims(hash: Array[Byte]): IO[Option[String]] =
    tx(sql"select coalesce(sso_claims, id_token) from session where token_hash = $hash".query[Option[
      String
    ]].option.map(_.flatten))

  def deleteSession(hash: Array[Byte]): IO[Unit] =
    tx(sql"delete from session where token_hash = $hash".update.run.void)

  def purgeExpired(now: Instant): IO[Unit] = tx(sql"delete from session where expires_at < $now".update.run *>
    sql"delete from login_state where created_at < now() - interval '1 hour'".update.run.void)

  // ---------------------------------------------------------------- ログイン途中の状態（OIDC）

  def saveLoginState(state: String, verifier: String, nonce: String, returnTo: String): IO[Unit] = tx(
    sql"insert into login_state (state, verifier, nonce, return_to) values ($state, $verifier, $nonce, $returnTo)".update.run.void
  )

  /** 取り出して消す（1回だけ使える）。 */
  def takeLoginState(state: String): IO[Option[(String, String, String)]] = tx(
    sql"""delete from login_state where state = $state and created_at > now() - interval '15 minutes'
          returning verifier, nonce, return_to""".query[(String, String, String)].option
  )

  // ---------------------------------------------------------------- APIキー

  def createKey(userId: UUID,
                name: String,
                prefix: String,
                hash: Array[Byte],
                scopes: List[String],
                expires: Option[Instant]): IO[ApiKeyDto] = tx(
    sql"""insert into api_key (id, user_id, name, prefix, key_hash, scopes, expires_at)
          values (${UUID.randomUUID()}, $userId, $name, $prefix, $hash, ${scopes.toArray}, $expires)
          returning id, name, prefix, scopes, created_at, expires_at, last_used_at, oauth_client""".query[ApiKeyDto].unique
  )

  def keys(userId: UUID): IO[List[ApiKeyDto]] = tx(
    sql"""select id, name, prefix, scopes, created_at, expires_at, last_used_at, oauth_client from api_key
          where user_id = $userId and revoked_at is null order by created_at desc""".query[ApiKeyDto].to[List]
  )

  def revokeKey(userId: UUID, id: UUID): IO[Boolean] = tx(
    sql"update api_key set revoked_at = now() where id = $id and user_id = $userId and revoked_at is null".update.run.map(
      _ > 0
    )
  )

  /** OAuth の連携で発行したキーに、使わなかったときの期限を付ける。 */
  def expireKeyAfterIdle(id: UUID, now: Instant): IO[Unit] =
    tx(sql"update api_key set expires_at = ${now.plus(UserStore.OAuthKeyIdle)} where id = $id".update.run.void)

  /** 有効なキー。最終使用日時は1分単位で記録する。 */
  def findKey(hash: Array[Byte], now: Instant): IO[Option[(User, List[Group], UUID, List[String], Option[String])]] =
    tx(
      (fr"""select k.id, k.user_id, k.scopes, k.oauth_client from api_key k join app_user u on u.id = k.user_id
          where k.key_hash = $hash and k.revoked_at is null and (k.expires_at is null or k.expires_at > $now) and""" ++
        UserStore.usable)
        .query[(UUID, UUID, List[String], Option[String])].option.flatMap {
          case None => none.pure[ConnectionIO]
          case Some((kid, uid, scopes, client)) =>
            for {
              // OAuth の連携のキーは、使うたびに期限を延ばす（使われなくなった連携は UserStore.OAuthKeyIdle で切れる）
              _ <- sql"""update api_key set last_used_at = $now,
                            expires_at = case when oauth_client is null then expires_at else ${now.plus(
                  UserStore.OAuthKeyIdle
                )} end
                          where id = $kid and (last_used_at is null or last_used_at < $now - interval '1 minute')""".update.run
              u <- findC(uid)
              gs <- groupsOf(uid)
            } yield u.map(x => (x, gs, kid, scopes, client))
        }
    )
}

object UserStore {

  /** OAuth の連携で発行したキーは、最後に使ってからこの期間で失効する。 */
  val OAuthKeyIdle: java.time.Duration = java.time.Duration.ofDays(90)

  /** 使える人の条件（別名 u の app_user）. 管理者が無効にしていない・IdP で止めていない. */
  private[db] val usable: Fragment = fr"not u.disabled and u.idp_revoked_at is null"
}
