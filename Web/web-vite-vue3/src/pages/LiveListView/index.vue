<template>
  <LiveList
    :logo-url="isMobile ? undefined : logoUrl"
    :brand-name="isMobile ? undefined : 'LiveKit'"
    @start-live="handleStartLive"
    @live-room-click="handleLiveRoomClick"
    @logout="handleLogout"
    language-switchable
    @language-change="saveLanguage"
    @preload-event="logPreloadEvent"
  />
</template>

<script setup lang="ts">
import { useRouter } from 'vue-router';
import { LiveList } from '@tencentcloud/livekit-web-vue3';
import { isMobile } from 'tuikit-atomicx-vue3';
import { RoutePath } from '../../router/routePath';
import { saveLanguage } from '../../utils/language';
import { logout } from '../../utils/login';
import type { LiveInfo } from 'tuikit-atomicx-vue3';
import type { PreloadEventInfo } from '@tencentcloud/livekit-web-vue3';

defineOptions({ name: 'LiveListView' });

const logoUrl = new URL('../../assets/logo.svg', import.meta.url).href;

const router = useRouter();

function handleStartLive() {
  router.push(RoutePath.LivePusher);
}

function handleLiveRoomClick(liveInfo: LiveInfo) {
  router.push({ path: RoutePath.LivePlayer, query: { liveId: liveInfo.liveId } });
}

async function handleLogout() {
  await logout();
  await router.push(RoutePath.Login);
}

function logPreloadEvent(event: PreloadEventInfo) {
  console.info('[live-preview]', event.name, event.liveId, event.reason ?? '', event.durationMs ?? '');
}
</script>
