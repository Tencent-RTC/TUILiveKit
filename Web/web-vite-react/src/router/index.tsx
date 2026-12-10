import type { ReactNode } from 'react';
import { createHashRouter, Navigate, useLocation, useOutlet } from 'react-router-dom';
import { isMobile, useLoginState } from 'tuikit-atomicx-react';
import { LiveList, LivePusher } from '@tencentcloud/livekit-web-react';
import { LivePlayerView, LoginView } from '../pages';
import { LeaveLiveGuard } from './LeaveLiveGuard';
import { LiveIdQuerySync } from './LiveIdQuerySync';
import { RoutePath } from './routePath';
import { logout } from '../utils/login';
import { useUploadCover } from '../utils/uploadCover';
import './liveListShell.scss';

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
      getWatchLink={liveId => `${window.location.origin}${window.location.pathname}#${RoutePath.LivePlayer}?liveId=${encodeURIComponent(liveId)}`}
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

/**
 * Mobile keeps the list mounted under the room page, like the iOS home in the navigation stack, so the
 * grid/preview session resumes in place. Desktop renders the plain routes and is unaffected.
 */
function LiveShellLayout() {
  const { pathname } = useLocation();
  const outlet = useOutlet();
  const onList = pathname === RoutePath.LiveList;
  const list = (
    <LiveList
      logoUrl={logoUrl}
      brandName="LiveKit"
      active={onList}
      onStartLive={() => router.navigate(RoutePath.LivePusher)}
      onLiveRoomClick={liveInfo => router.navigate({ pathname: RoutePath.LivePlayer, search: `?liveId=${liveInfo.liveId}` })}
      onPreloadEvent={event => console.info('[live-preview]', event.name, event.liveId, event.reason ?? '', event.durationMs ?? '')}
      languageSwitchable
      onLogout={async () => {
        await logout();
        await router.navigate(RoutePath.Login);
      }}
    />
  );

  if (!isMobile) {
    return <>{onList ? list : outlet}</>;
  }

  return (
    <div className="live-list-shell">
      <div
        className="live-list-shell-page"
        aria-hidden={!onList}
        style={onList ? undefined : { visibility: 'hidden' }}
      >
        {list}
      </div>
      {!onList && <div className="live-list-shell-page">{outlet}</div>}
    </div>
  );
}

export const router = createHashRouter([{
  path: RoutePath.Home,
  element: <Navigate to={RoutePath.LiveList} replace />,
}, {
  path: RoutePath.Login,
  element: <LoginView />,
}, {
  element: (
    <RequireLogin>
      <LiveShellLayout />
    </RequireLogin>
  ),
  children: [{
    path: RoutePath.LiveList,
    element: null,
  }, {
    path: RoutePath.LivePlayer,
    element: <LeaveLiveGuard><LivePlayerView /></LeaveLiveGuard>,
  }],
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
}]);
