<script lang="scala">
import stui.web.*

// サイドバーの「⋯」で開くモーダル: 自分だけの表示名と色をその場で変えられる. 下に、押すとすぐ行う操作を並べる.
case class Props(menu: ChannelMenuOf)

def close(): Unit = Store.channelMenu := None
def run(action: () => Unit): Unit = { close(); action() }
</script>

<template>
  <Modal :onClose="_ => close()">
    <h2>{{ Store.prefix(props.menu.channel.kind) }}{{ Store.title(props.menu.channel) }}</h2>
    <ChannelLook :channel="props.menu.channel" :onSaved="_ => close()" :onCancel="Some(() => close())" />
    <div class="acts">
      <button v-for="a in props.menu.actions" :key="a._1" type="button" class="act" @click="run(a._2)">{{ a._1 }}</button>
    </div>
  </Modal>
</template>

<style scoped>
.acts { display: flex; flex-direction: column; margin-top: 1rem; padding-top: .6rem; border-top: 1px solid var(--line); }
.act { justify-content: flex-start; text-align: left; border: none; background: none; padding: .5rem .55rem; border-radius: 7px; }
.act:hover { background: var(--accent-weak); }
</style>
