import { useNavigationType, useNavigate, useSearchParams } from 'react-router-dom';
import { isMobile } from 'tuikit-atomicx-react';
import { LivePlayer as KitLivePlayer } from '@tencentcloud/livekit-web-react';
import { RoutePath } from '../../router';
import { logout } from '../../utils/login';

export function LivePlayerView() {
  const navigate = useNavigate();
  const navigationType = useNavigationType();
  const [searchParams] = useSearchParams();
  const liveId = searchParams.get('liveId') ?? '';

  // Mobile: closing the room pops back to the list, which stayed mounted (iOS popViewController).
  // Desktop keeps its original navigation.
  const leave = () => {
    if (isMobile && navigationType === 'PUSH') {
      navigate(-1);
      return;
    }
    navigate(RoutePath.LiveList, isMobile ? { replace: true } : undefined);
  };

  return (
    <KitLivePlayer
      liveId={liveId}
      languageSwitchable
      onLeave={leave}
      onStartLive={() => navigate(RoutePath.LivePusher, { replace: true })}
      onLiveRoomClick={liveInfo => navigate({ pathname: RoutePath.LivePlayer, search: `?liveId=${encodeURIComponent(liveInfo.liveId)}` }, { replace: true })}
      onLogout={async () => {
        await logout();
        await navigate(RoutePath.Login);
      }}
    />
  );
}
