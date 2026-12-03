<template>
  <div ref="rootRef" class="lang-toggle" :class="{ 'is-open': isOpen }">
    <button type="button" class="lang-toggle-button" :aria-label="t('LiveKit.Language.Title')" aria-haspopup="menu" :aria-expanded="isOpen" @click="isOpen = !isOpen">
      <svg width="15" height="15" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" aria-hidden="true"><circle cx="12" cy="12" r="9" /><path d="M3 12h18" /><path d="M12 3a14 14 0 0 1 0 18a14 14 0 0 1 0-18Z" /></svg>
      <span>{{ LANGUAGE_LABELS[current] }}</span>
      <svg class="lang-toggle-arrow" width="12" height="12" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="m6 9 6 6 6-6" /></svg>
    </button>
    <div class="lang-toggle-menu" role="menu">
      <button v-for="value in LANGUAGES" :key="value" type="button" class="lang-toggle-item" role="menuitemradio" :aria-checked="value === current" @click="switchTo(value)">
        <span>{{ LANGUAGE_LABELS[value] }}</span>
        <svg v-if="value === current" width="14" height="14" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="m5 12 5 5 9-10" /></svg>
      </button>
    </div>
  </div>
</template>

<script setup lang="ts">
import { computed, ref, shallowRef, watch } from 'vue';
import { useUIKit } from '@tencentcloud/uikit-base-component-vue3';
import { LANGUAGE_LABELS, LiveLanguage, toLiveLanguage } from '@tencentcloud/livekit-web-vue3';
import { saveLanguage } from '../../utils/language';

const LANGUAGES = Object.values(LiveLanguage);

const { t, language, setLanguage } = useUIKit();
const current = computed(() => toLiveLanguage(language.value));
const rootRef = shallowRef<HTMLElement | null>(null);
const isOpen = ref(false);

function switchTo(value: LiveLanguage) {
  setLanguage(value);
  saveLanguage(value);
  isOpen.value = false;
  (document.activeElement as HTMLElement | null)?.blur();
}

watch(isOpen, (open, _, onCleanup) => {
  if (!open) {
    return;
  }
  const close = (event: PointerEvent) => {
    if (!rootRef.value?.contains(event.target as Node)) {
      isOpen.value = false;
    }
  };
  document.addEventListener('pointerdown', close);
  onCleanup(() => document.removeEventListener('pointerdown', close));
});
</script>

<style lang="scss" src="./LanguageToggle.scss"></style>
