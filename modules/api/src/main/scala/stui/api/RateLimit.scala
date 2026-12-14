package stui.api

import cats.effect.*
import org.http4s.*
import sbirds.auth.Crypto
import sbirds.http.RateLimit.Path
import sbirds.http.RateLimitConfig
import stui.core.ErrorCode

import scala.concurrent.duration.FiniteDuration

/**
 * stui の数え方（どの入口をどのカウンタで数えるか）.
 * 共通の数え方（/auth/…・/oauth/authorize は auth、/oauth/token・/oauth/revoke・/api/public/… は public の枠）は
 * sbirds-lib の RateLimit.standard. ここでは、stui だけの違いを決める.
 * 受信の Webhook（POST /hooks/{token}）は、CI や監視が同じ IP から大量に送るのが正常なので IP では数えず、
 * トークンごと（ハッシュで数える. 平文のトークンはメモリにも置かない）に 1 分あたり hookPerMinute 回までにする（0 なら数えない）.
 * 超えたら 429（WebhookTooManyRequests. Retry-After 付き）.
 */
object RateLimit {

  def apply(routes: HttpRoutes[IO],
            cfg: RateLimitConfig,
            hookPerMinute: Int = Limits().hookPerMinute,
            clock: IO[FiniteDuration] = IO.realTime): HttpRoutes[IO] = {
    val hooks = sbirds.http.RateLimit.counter(cfg.perNode(hookPerMinute), clock).toList
    val byToken = sbirds.http.RateLimit.keyed(routes, ErrorCode.WebhookTooManyRequests)(req =>
      IO.pure(hookToken(req).map(t => "hook:" + Crypto.hex(Crypto.sha256(t))))
    )(req => if hookToken(req).isDefined then hooks else Nil)
    sbirds.http.RateLimit.standard(byToken, cfg, ErrorCode.TooManyRequests, clock) { b =>
      { case Path("hooks" :: _) => b.skip }
    }
  }

  /** 受信の Webhook の要求なら、そのトークン. */
  private def hookToken(req: Request[IO]): Option[String] = req match {
    case Path("hooks" :: token :: Nil) if req.method == Method.POST => Some(token)
    case _ => None
  }
}
