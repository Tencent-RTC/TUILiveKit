# CHANGELOG

**English** | [简体中文](./CHANGELOG.zh-CN.md)

---

## [6.6.14] - 2026-12-17

### Changed

- Upgraded to LiveKit 6.6.14. See the Kit changelog for details.

## [6.6.13] - 2026-12-16

### Changed

- Upgraded to LiveKit 6.6.13 and tuikit-atomicx-vue3 6.8.1: push templates, 802 co-host connection and PK, and more. See the Kit changelog for details.

### Fixed

- Fixed Vite resolving dependencies from an ancestor `node_modules`, which could pick the wrong version during local linking.

## [6.6.12] - 2026-12-11

### Changed

- Upgraded to LiveKit 6.6.12: AI noise reduction for H5 hosts and improved gift combos. See the Kit changelog for details.

## [6.6.11] - 2026-12-10

### Feat

- On mobile, returning from a live room to the live list keeps its state (Grid or Preview tab and browsing position), and swiping between rooms no longer adds history entries.
- The login page validates the userID: only letters, digits, and underscores, 1–20 characters; invalid input shows a hint and cannot be submitted.

### Changed

- Upgraded to LiveKit 6.6.11 and tuikit-atomicx-vue3 6.7.8; see the kit changelog for device selection, preview and swipe playback, co-host PK, and other changes.

### Fixed

- Fixed the mobile login page bottom bar being wider than the screen.

## [6.6.10] - 2026-12-03

### Feat

- Live cover upload is supported: the upload service address is injected through the build-time variable `VITE_UPLOAD_SERVER_BASE_URL` (see `.env.example`), and upload is enabled only after the service is reachable.
- During auto login, the login page shows a welcome-back avatar, the user name (UserID mode only), and an animated status; after success, the avatar turns into a check mark before navigating. If auto login fails, the page falls back to manual login.
- The login page language switch is now a dropdown, matching the host and audience pages.
- The live list logs preview preload events to the console; on mobile, the live list no longer shows the logo and brand name.

### Changed

- Upgraded to LiveKit 6.6.10 and tuikit-atomicx-vue3 6.7.7; see the kit changelog for cover upload, quoted barrage, share poster, and other changes.
- `.gitignore` ignores all `.env` files except `.env.example`.

## [6.6.9] - 2026-11-27

### Feat

- The login page adds a Chinese/English language switch, and the live list, host, and audience pages enable the kit language switch. The selected language is remembered after a refresh.

### Changed

- Upgraded to LiveKit 6.6.9; see the kit changelog for language switch details.

## [6.6.8] - 2026-11-27

### Changed

- Upgraded to LiveKit 6.6.8; the H5 host Share action now copies the watch link.
- The GitHub login page does not offer staying signed in for 30 days.

## [6.6.7] - 2026-11-26

### Feat

- The login page is redesigned.

### Changed

- Upgraded to LiveKit 6.6.7 and tuikit-atomicx-vue3 6.7.6; see the kit changelog for live experience changes.

## [6.6.6] - 2026-11-19

### Feat

- After the host goes live, the page URL automatically includes the current `liveId`.
- The host page passes `getWatchLink` to `LivePusher`, so the header button copies the audience watch link directly.

### Changed

- Upgraded to LiveKit 6.6.6 and tuikit-atomicx-vue3 6.7.5; see the kit changelog for live experience changes.
- The page disables scroll-boundary bounce (`overscroll-behavior: none`).

## [6.6.5] - 2026-11-12

### Feat

- Leaving the page through a route change while the host is live, or while an audience member is on a co-guest seat, now asks for confirmation via the kit's `requestLeaveLive()`, and stays on the page when canceled (Vue3 and React demos).

### Changed

- In the Vue3 demo, the live list and host pages are now demo page components (`LiveListView`, `LivePusherView`) that listen to events such as `@start-live` and `@leave` and navigate with `useRouter`. The router config now holds only the route table and guards, and no longer passes event callbacks through `props`.
- Upgraded to LiveKit 6.6.5; see the kit changelog for H5/PC live experience changes.

## [6.6.2] - 2026-10-29

### Feat

- The live room list page now uses the kit's `LiveList`, and the host page uses `LivePusher`.
- Audiences can tap an empty seat to request to join it, and the selected seat is kept in the request.
- Co-guest options follow the live template: the PC co-guest dialog shows only the modes the current template supports, and H5 hides the video entry when the template does not support video co-guest.

### Fixed

- Tapping an empty seat is no longer treated as a like.
- If the template changes during authorization, whether to turn on the camera is decided by the latest template.
- The H5 beauty sliders no longer lag, and beauty values map to the SDK value ranges correctly.
- On H5, the circular backdrop no longer remains after the countdown before going live, and the front camera view is no longer zoomed in on iOS after going live.
- Added a back button to the H5 pre-live page, and centered the mirror option in More settings.
- H5 live status distinguishes audio/video off, errors, and stuttering. Live data and the live summary show gift income and comment counts, with large numbers shown compactly.
- Removed the remote camera and microphone switches from H5 host co-guest management.
- The H5 co-guest stage picks the split layout from the seat template, and co-guest layout names and order are aligned between PC and H5.
- Dialogs opened by a PC host during a live stream no longer cover the video.
- Removed the mock audience level and the follow button from H5 barrage.
- The H5 host live video is now vertically centered on the stage, so the bottom of the host video and co-guest tiles are no longer cut off.
