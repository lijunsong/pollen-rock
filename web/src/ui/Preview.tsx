import { useRef } from 'react';
import { previewUrl } from '../core/api';
import type { Preview as PreviewState } from '../core/document';
import type { Trace } from '../core/trace';

export function Preview({ preview, trace }: { preview: PreviewState | null; trace: Trace | null }) {
  const scroll = useRef(0);
  const error = trace?.error;
  return (
    <section className="pane preview-pane" aria-label="Preview">
      <header className="bar">
        <h2>{preview?.output ?? 'Preview'}</h2>
        {trace?.status === 'running' && <span className="status" role="status">Running…</span>}
      </header>
      {error && (
        <pre className="build-error" role="alert">
          {error.message}
        </pre>
      )}
      {preview && (
        <iframe
          title="Rendered page"
          src={previewUrl(preview.output, preview.revision)}
          onLoad={(event) => {
            // Stay at the same place when the page is rendered again
            const page = event.currentTarget.contentWindow;
            if (!page) return;
            page.scrollTo(0, scroll.current);
            page.addEventListener('scroll', () => { scroll.current = page.scrollY; });
          }}
        />
      )}
    </section>
  );
}
