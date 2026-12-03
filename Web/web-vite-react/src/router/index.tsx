import type { ReactNode } from 'react';
import { createHashRouter, Navigate, useLocation } from 'react-router-dom';
import { useLoginState } from 'tuikit-atomicx-react';
import { LiveList, LivePusher } from '@tencentcloud/livekit-web-react';
import { LivePlayerView, LoginView } from '../pages';
import { LeaveLiveGuard } from './LeaveLiveGuard';
import { LiveIdQuerySync } from './LiveIdQuerySync';
import { RoutePath } from './routePath';
import { logout } from '../utils/login';
import { useUploadCover } from '../utils/uploadCover';

export { RoutePath };

const logoUrl = new URL('../assets/logo.svg', import.meta.url).href;

function RequireLogin({ children }: { children: ReactNode }) {
  const { loginUserInfo } = useLoginState();
  const { pathname, search } = useLocation();
  if (loginUserInfo?.userId) {
    return children;
  }
  return <Navigate to={`${RoutePath.Login}?from=${encodeURIComponent(pathname + search)}`} replace />;
}

function LivePusherRoute() {
  const uploadCover = useUploadCover();
  return (
    <LivePusher
      logoUrl={logoUrl}
      brandName="LiveKit"
      getWatchLink={liveId => new URL(router.createHref({ pathname: RoutePath.LivePlayer, search: `?liveId=${encodeURIComponent(liveId)}` }), window.location.href).href}
      uploadCover={uploadCover}
      onLeave={() => router.navigate(RoutePath.LiveList)}
      languageSwitchable
      onLogout={async () => {
        await logout();
        await router.navigate(RoutePath.Login);
      }}
    />
  );
}

export const router = createHashRouter([{
  path: RoutePath.Home,
  element: <Navigate to={RoutePath.LiveList} replace />,
}, {
  path: RoutePath.Login,
  element: <LoginView />,
}, {
  path: RoutePath.LiveList,
  element: (
    <RequireLogin>
      <LiveList
        logoUrl={logoUrl}
        brandName="LiveKit"
        onStartLive={() => router.navigate(RoutePath.LivePusher)}
        onLiveRoomClick={liveInfo => router.navigate({ pathname: RoutePath.LivePlayer, search: `?liveId=${liveInfo.liveId}` })}
        onPreloadEvent={event => console.info('[live-preview]', event.name, event.liveId, event.reason ?? '', event.durationMs ?? '')}
        languageSwitchable
        onLogout={async () => {
          await logout();
          await router.navigate(RoutePath.Login);
        }}
      />
    </RequireLogin>
  ),
}, {
  path: RoutePath.LivePusher,
  element: (
    <RequireLogin>
      <LeaveLiveGuard>
        <LiveIdQuerySync>
          <LivePusherRoute />
        </LiveIdQuerySync>
      </LeaveLiveGuard>
    </RequireLogin>
  ),
}, {
  path: RoutePath.LivePlayer,
  element: <RequireLogin><LeaveLiveGuard><LivePlayerView /></LeaveLiveGuard></RequireLogin>,
}]);
