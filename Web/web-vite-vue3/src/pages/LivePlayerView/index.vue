<template>
  <LivePlayer
    :live-id="liveId"
    @leave="handleLeave"
    @live-room-click="handleLiveRoomClick"
    @start-live="router.replace(RoutePath.LivePusher)"
    @logout="handleLogout"
    language-switchable
    @language-change="saveLanguage"
  />
</template>

<script setup lang="ts">
import { useRouter } from 'vue-router';
import { LivePlayer } from '@tencentcloud/livekit-web-vue3';
import { isMobile } from 'tuikit-atomicx-vue3';
import { RoutePath } from '../../router';
import { saveLanguage } from '../../utils/language';
import { logout } from '../../utils/login';
import type { LiveInfo } from 'tuikit-atomicx-vue3';

defineProps<{
  liveId: string;
}>();

const router = useRouter();

// Mobile: closing the room pops back to the kept-alive list (iOS popViewController); in-room swipes use replace,
// so history.back() returns to the list with its grid/preview state intact. Desktop keeps its original navigation.
function handleLeave() {
  if (!isMobile) {
    router.push(RoutePath.LiveList);
    return;
  }
  const back = router.options.history.state.back;
  if (typeof back === 'string' && back.startsWith(RoutePath.LiveList)) {
    router.back();
    return;
  }
  router.replace(RoutePath.LiveList);
}

function handleLiveRoomClick(liveInfo: LiveInfo) {
  router.replace({ path: RoutePath.LivePlayer, query: { liveId: liveInfo.liveId } });
}

async function handleLogout() {
  await logout();
  await router.push(RoutePath.Login);
}
</script>
