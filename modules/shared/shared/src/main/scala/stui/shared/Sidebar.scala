package stui.shared

import io.circe.*
import io.circe.derivation.{Configuration, ConfiguredDecoder}

import java.util.UUID

// ------------------------------------------------------------------ サイドバーの並び（利用者ごと）

/** 利用者が作ったチャンネルのグループ. id は画面で決める（UUID の文字列）. collapsed は畳んでいるか. */
final case class SidebarGroupDto(id: String, name: String, channelIds: List[UUID] = Nil, collapsed: Boolean = false)
  derives Encoder.AsObject

object SidebarGroupDto {
  private given Configuration = Configuration.default.withDefaults
  given Decoder[SidebarGroupDto] = ConfiguredDecoder.derived[SidebarGroupDto]
}

/**
 * サイドバーの並び（利用者ごとにサーバーに覚え、端末をまたいで同じにする）.
 * groups は自分で作ったグループ（上から順）. order は「チャンネル」の区分の並び（ここに無いチャンネルは後ろに名前の順）.
 * グループに入れたチャンネルは、お気に入り・チャンネル・ボイス・DM の区分には出さない.
 */
final case class SidebarLayoutDto(groups: List[SidebarGroupDto] = Nil, order: List[UUID] = Nil)
  derives Encoder.AsObject {

  /** グループに入れたチャンネル. */
  def grouped: Set[UUID] = groups.flatMap(_.channelIds).toSet

  /** 整える（名前の前後の空白・空の名前のグループ・重なりを除き、1 つのチャンネルは 1 つのグループだけに. 数と長さは上限まで）. */
  def clean: SidebarLayoutDto = {
    val gs = groups.map(g => g.copy(name = g.name.trim.take(SidebarLayoutDto.MaxName)))
      .filter(g => g.name.nonEmpty && g.id.nonEmpty && g.id.length <= 40).distinctBy(
        _.id
      ).take(SidebarLayoutDto.MaxGroups)
    val (kept, _) = gs.foldLeft((List.empty[SidebarGroupDto], Set.empty[UUID])) { case ((acc, seen), g) =>
      val ids = g.channelIds.distinct.filterNot(seen).take(SidebarLayoutDto.MaxIds)
      (acc :+ g.copy(channelIds = ids), seen ++ ids)
    }
    val in = kept.flatMap(_.channelIds).toSet
    SidebarLayoutDto(kept, order.distinct.filterNot(in).take(SidebarLayoutDto.MaxIds))
  }
}

object SidebarLayoutDto {
  val MaxGroups = 50
  val MaxName = 40
  val MaxIds = 2000
  private given Configuration = Configuration.default.withDefaults
  given Decoder[SidebarLayoutDto] = ConfiguredDecoder.derived[SidebarLayoutDto]
}
