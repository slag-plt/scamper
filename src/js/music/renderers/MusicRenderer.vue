<script setup lang="ts">
import { ref, onUnmounted } from 'vue'
import { Composition, music_playComposition } from '../index'
import { waf } from '../webaudiofont/webaudiofont'

const props = defineProps<{ value: Composition }>()

const timer = ref<number | undefined>(undefined)

async function play() {
  const player = waf()
  if (!player) return

  if (player.audioContext.state === 'suspended') {
    await player.audioContext.resume().catch(console.error)
  }
  // One performance at a time, or stopping would only end the last one.
  stop()
  timer.value = music_playComposition(props.value)
}

function stop() {
  // The queue has the notes of all players, so only one that plays may empty it.
  if (timer.value === undefined) return
  window.clearInterval(timer.value)
  timer.value = undefined
  const player = waf()
  player?.player.cancelQueue(player.audioContext)
}

onUnmounted(stop)
</script>

<template>
  <span>
    <button @click="play">▶</button>
    <button @click="stop">■</button>
  </span>
</template>
