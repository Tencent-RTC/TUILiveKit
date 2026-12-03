import { useEffect, useRef, useState } from 'react';
import { useUIKit } from '@tencentcloud/uikit-base-component-react';
import { LANGUAGE_LABELS, LiveLanguage, toLiveLanguage } from '@tencentcloud/livekit-web-react';
import './LanguageToggle.scss';

const LANGUAGES = Object.values(LiveLanguage);

export function LanguageToggle() {
  const { t, language, setLanguage } = useUIKit();
  const current = toLiveLanguage(language);
  const rootRef = useRef<HTMLDivElement>(null);
  const [isOpen, setIsOpen] = useState(false);

  const switchTo = (value: LiveLanguage) => {
    setLanguage(value);
    setIsOpen(false);
    (document.activeElement as HTMLElement | null)?.blur();
  };

  useEffect(() => {
    if (!isOpen) {
      return undefined;
    }
    const close = (event: PointerEvent) => {
      if (!rootRef.current?.contains(event.target as Node)) {
        setIsOpen(false);
      }
    };
    document.addEventListener('pointerdown', close);
    return () => document.removeEventListener('pointerdown', close);
  }, [isOpen]);

  return (
    <div ref={rootRef} className={`lang-toggle${isOpen ? ' is-open' : ''}`}>
      <button type="button" className="lang-toggle-button" aria-label={t('LiveKit.Language.Title')} aria-haspopup="menu" aria-expanded={isOpen} onClick={() => setIsOpen(!isOpen)}>
        <svg width="15" height="15" viewBox="0 0 24 24" fill="none" stroke="currentColor" strokeWidth="1.8" strokeLinecap="round" aria-hidden="true"><circle cx="12" cy="12" r="9" /><path d="M3 12h18" /><path d="M12 3a14 14 0 0 1 0 18a14 14 0 0 1 0-18Z" /></svg>
        <span>{LANGUAGE_LABELS[current]}</span>
        <svg className="lang-toggle-arrow" width="12" height="12" viewBox="0 0 24 24" fill="none" stroke="currentColor" strokeWidth="2" strokeLinecap="round" strokeLinejoin="round" aria-hidden="true"><path d="m6 9 6 6 6-6" /></svg>
      </button>
      <div className="lang-toggle-menu" role="menu">
        {LANGUAGES.map(value => (
          <button key={value} type="button" className="lang-toggle-item" role="menuitemradio" aria-checked={value === current} onClick={() => switchTo(value)}>
            <span>{LANGUAGE_LABELS[value]}</span>
            {value === current && <svg width="14" height="14" viewBox="0 0 24 24" fill="none" stroke="currentColor" strokeWidth="2" strokeLinecap="round" strokeLinejoin="round" aria-hidden="true"><path d="m5 12 5 5 9-10" /></svg>}
          </button>
        ))}
      </div>
    </div>
  );
}
