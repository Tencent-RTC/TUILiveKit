<template>
  <UIKitProvider theme="dark" :language="initialLanguage">
    <!-- Mobile only: like the iOS home in the navigation stack, the list page survives room visits and resumes in place. -->
    <RouterView v-slot="{ Component }">
      <KeepAlive :include="keepAlivePages">
        <component :is="Component" />
      </KeepAlive>
    </RouterView>
  </UIKitProvider>
</template>

<script setup lang="ts">
import { UIKitProvider } from '@tencentcloud/uikit-base-component-vue3';
import { isMobile } from 'tuikit-atomicx-vue3';
import { readLanguage } from './utils/language';

const initialLanguage = readLanguage();
const keepAlivePages = isMobile ? ['LiveListView'] : [];
</script>
