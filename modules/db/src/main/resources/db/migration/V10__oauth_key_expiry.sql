-- OAuth の連携で発行したキーに、使わなかったときの期限を付ける（最後に使ってから90日。使うたびに延びる. UserStore.OAuthKeyIdle）
update api_key set expires_at = coalesce(last_used_at, created_at) + interval '90 days'
 where oauth_client is not null and expires_at is null and revoked_at is null;
