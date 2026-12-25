<script lang="scala">
import stui.web.*
import stui.shared.*

// チャンネルの自分だけの見た目: 表示名・アイコン・カラーラベル（ほかの人の画面と、元の名前は変わらない）.
// チャンネルの設定の「自分の表示」と、サイドバーの「⋯」から使う.
case class Props(channel: ChannelDto, onSaved: ChannelDto => Unit = _ => (), onCancel: Option[() => Unit] = None)
case class State(name: RV[String], color: RV[String], icon: RV[String])

// 開いている画面が持つチャンネルは古いことがある（サイドバーから変えた後など）ので、一覧の新しい値から始める
def initState(props: Props) = {
  val c = Store.channel(props.channel.id).getOrElse(props.channel)
  State(RV(c.nickname), RV(c.color), RV(c.icon))
}

def save(s: State, props: Props): Unit =
  Toasts.report(Api.prefs(props.channel.id, MemberPrefReq(None, None, None, None, Some(s.name.v), Some(s.color.v), Some(s.icon.v)))) { c =>
    Store.replace(c); Toasts.show("自分の表示を保存しました"); props.onSaved(c)
  }

def swatch(s: State, c: String) = s.color.mapC(x => s"sw cl-$c" + (if (x == c) " on" else ""))
def noneCls(s: State) = s.color.mapC(x => if (x.isEmpty) "small on" else "small")
/** 1 対 1 の DM は、相手のアイコンを出すので選べない. */
def hasIcon(props: Props): Boolean = props.channel.kind != ChannelKind.Dm
def changedIcon(s: State) = s.icon.mapC(_.nonEmpty)
def original(props: Props): String = Store.realTitle(props.channel)
</script>

<template>
  <form @submit.prevent="save(s, props)">
    <label class="field">表示名<input type="text" v-model="s.name" maxlength="80" :placeholder="original(props)"></label>
    <p class="muted small">空にすると元の名前（{{ original(props) }}）で表示します。</p>
    <div v-if="hasIcon(props)" class="field">アイコン
      <div class="icon">
        <EmojiField :emoji="s.icon" :empty="Store.kindIcon(props.channel)" title="アイコンを選ぶ" />
        <button v-if="changedIcon(s)" type="button" class="small" @click='s.icon := ""'>元の印（{{ Store.kindIcon(props.channel) }}）に戻す</button>
        <span class="muted small">絵文字か、「カスタム」に登録した画像を選べます（登録した画像は、ほかの人も絵文字として使えます）。</span>
      </div>
    </div>
    <div class="field">カラーラベル
      <div class="colors">
        <button type="button" :class="noneCls(s)" @click='s.color := ""'>なし</button>
        <button v-for="c in ChannelColor.names" type="button" :class="swatch(s, c._1)" :title="c._2" :aria-label="c._2" @click="s.color := c._1"></button>
      </div>
    </div>
    <p class="muted small">表示名・アイコン・色は自分の画面だけに出ます（どの端末でも同じ）。ほかの人の画面と、元の名前は変わりません。</p>
    <div class="actions left"><button type="submit" class="primary">保存</button>
      <button v-if="props.onCancel.isDefined" type="button" @click="props.onCancel.foreach(_())">キャンセル</button></div>
  </form>
</template>

<style scoped>
.icon { display: flex; flex-wrap: wrap; align-items: center; gap: .5rem; margin-top: .3rem; }
.colors { display: flex; flex-wrap: wrap; align-items: center; gap: .5rem; margin-top: .3rem; }
.sw { width: 1.8rem; height: 1.8rem; padding: 0; border-radius: 50%; background: var(--cl); border: 2px solid var(--bg); }
.on { outline: 2px solid var(--accent); }
.left { justify-content: flex-start; }
</style>
