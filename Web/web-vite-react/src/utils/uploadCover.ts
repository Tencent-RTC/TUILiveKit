import { useEffect, useState } from 'react';

const UPLOAD_SERVER_BASE_URL = (import.meta.env.VITE_UPLOAD_SERVER_BASE_URL ?? '').replace(/\/+$/, '');
const UPLOAD_TIMEOUT = 20_000;
const CONFIG_TIMEOUT = 5_000;

function timeoutSignal(ms: number): AbortSignal {
  const controller = new AbortController();
  setTimeout(() => controller.abort(), ms);
  return controller.signal;
}

async function uploadCoverImage(file: File): Promise<string> {
  const formData = new FormData();
  formData.append('type', 'cover');
  formData.append('file', file);
  const response = await fetch(`${UPLOAD_SERVER_BASE_URL}/api/upload/image`, {
    method: 'POST',
    body: formData,
    signal: timeoutSignal(UPLOAD_TIMEOUT),
  });
  if (!response.ok) {
    throw new Error(`Upload failed: ${response.status}`);
  }
  const result = await response.json();
  if (result?.code !== 0 || !result.data?.url) {
    throw new Error(result?.message || 'Upload failed');
  }
  return result.data.url;
}

async function isUploadEnabled(): Promise<boolean> {
  if (!UPLOAD_SERVER_BASE_URL) {
    return false;
  }
  try {
    const response = await fetch(`${UPLOAD_SERVER_BASE_URL}/api/upload/config`, { signal: timeoutSignal(CONFIG_TIMEOUT) });
    const result = response.ok ? await response.json() : undefined;
    return result?.code === 0 && result.data?.enabled === true;
  } catch {
    return false;
  }
}

const uploadEnabled = isUploadEnabled();

export function useUploadCover() {
  const [uploadCover, setUploadCover] = useState<typeof uploadCoverImage>();

  useEffect(() => {
    let isCurrent = true;
    uploadEnabled.then((isEnabled) => {
      if (isCurrent && isEnabled) {
        setUploadCover(() => uploadCoverImage);
      }
    });
    return () => {
      isCurrent = false;
    };
  }, []);

  return uploadCover;
}
