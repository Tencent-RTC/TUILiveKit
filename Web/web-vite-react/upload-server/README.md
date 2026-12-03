# TUI LiveKit Upload Server

A small upload server for the TUI LiveKit demos. The live room cover only accepts an image URL, so the demo sends the picked image here, the server stores it in your own bucket (Tencent Cloud COS, Alibaba Cloud OSS, or your own upload API), and returns the public URL.

Storage keys stay on the server. Never put them in front-end code.

> **Demo only.** The upload API has no login check and no rate limit, and it allows requests from any origin. Do not expose it to the public internet as is. See [Before going live](#before-going-live).

## Run locally

Requires Node.js 18 or later.

```bash
npm install
cp .env.example .env   # then fill in one storage provider
npm run start          # listens on http://0.0.0.0:3071 by default
```

Check that it works:

```bash
curl http://127.0.0.1:3071/api/upload/config
# {"code":0,"message":"success","data":{"enabled":true,"provider":"cos"}}
```

`enabled` is `false` until every field of the selected provider is filled in.

## Configure

All settings come from environment variables or `.env`. Keep `.env` out of version control.

| Variable | Description |
|---|---|
| `PORT` / `HOST` | Listen address. Defaults to `3071` / `0.0.0.0`. |
| `STORAGE_PROVIDER` | `cos`, `oss`, or `custom`. Defaults to `cos`. |

Tencent Cloud COS (`cos`):

| Variable | Description |
|---|---|
| `COS_SECRET_ID` / `COS_SECRET_KEY` | API key of a sub-account that can only write the cover directory. This is not the SDKAppID secret key. |
| `COS_BUCKET` / `COS_REGION` | Bucket name (with APPID) and region, for example `ap-guangzhou`. |
| `COS_PATH_PREFIX` | Directory for uploaded files, for example `live/cover`. |
| `COS_CDN_DOMAIN` | Optional. When set, returned URLs use this domain instead of the default COS domain. |

The bucket must be public-read and private-write, and returned URLs must be permanent (no signature), because the cover URL is stored in the live room info.

Alibaba Cloud OSS (`oss`) uses `OSS_ACCESS_KEY_ID`, `OSS_ACCESS_KEY_SECRET`, `OSS_BUCKET`, `OSS_ENDPOINT`, and `OSS_PATH_PREFIX`.

Your own upload API (`custom`) uses `CUSTOM_UPLOAD_URL`, `CUSTOM_UPLOAD_FIELD` (form field name, default `file`), `CUSTOM_RESPONSE_URL_FIELD` (path of the URL in the response, default `data.url`), `CUSTOM_AUTH_HEADER`, `CUSTOM_ACCESS_DOMAIN`, and `CUSTOM_PATH_PREFIX`.

## API

- `GET /api/upload/config` returns whether uploading is configured.
- `POST /api/upload/image` takes `multipart/form-data` with `type=cover` and `file`. Covers must be JPG, PNG, GIF, or WebP, up to 2 MB. Returns `{ code: 0, data: { url, key, size, mimetype, provider } }`.

## Connect the demo

Set the server address in the demo before starting it, for example in `.env.development.local`:

```bash
VITE_UPLOAD_SERVER_BASE_URL=http://127.0.0.1:3071
```

When the variable is empty, the demo hides the upload entry and only offers the preset covers. A page served over HTTPS can only call an HTTPS upload server.

You can also skip this server: pass your own `uploadCover(file) => Promise<string>` to `LivePusher` and return the uploaded image URL.

## Deploy to Tencent Cloud SCF

1. Run `npm install --omit=dev`, then create a Web function with the Node.js 18 runtime and upload this directory, including `node_modules` but not `.env`.
2. Keep `scf_bootstrap` executable (`chmod 755 scf_bootstrap`). It starts the server on port 9000, which SCF Web functions require.
3. Set the storage variables above as function environment variables.
4. Use the function's HTTPS address as `VITE_UPLOAD_SERVER_BASE_URL`.

## Before going live

Add these before the upload API is reachable by real users:

- **Login check**: require `SDKAppID`, `userId`, and `userSig` with each upload and verify the `userSig` on the server.
- **Origin allowlist**: replace `Access-Control-Allow-Origin: *` in `src/index.js` with your own domains.
- **Rate limit**: limit uploads per user and per IP.
- **Storage lifecycle**: set a lifecycle rule (for example, delete after 30 days) on the upload directory.
