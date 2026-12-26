import { useEffect, useRef } from 'react';
import { stem } from '../core/paths';
import type { Prompt, Workspace } from '../core/workspace';

const TEXT: Record<Prompt['kind'], { title: string; submit: string }> = {
  newFile: { title: 'Path of the new file', submit: 'Create' },
  newDirectory: { title: 'Path of the new folder', submit: 'Create' },
  move: { title: 'New name or path', submit: 'Rename' },
  delete: { title: 'Confirm deletion', submit: 'Delete' },
};

export function PromptForm({ prompt, workspace }: { prompt: Prompt; workspace: Workspace }) {
  const input = useRef<HTMLInputElement>(null);
  const button = useRef<HTMLButtonElement>(null);
  useEffect(() => {
    (input.current ?? button.current)?.focus();
    if (!input.current) return;
    const { from, to } = stem(input.current.value);
    input.current.setSelectionRange(from, to);
  }, []);

  const { title, submit } = TEXT[prompt.kind];
  return (
    <form
      className="prompt"
      aria-label={title}
      onSubmit={(event) => {
        event.preventDefault();
        void workspace.answer(input.current?.value);
      }}
      onKeyDown={(event) => { if (event.key === 'Escape') workspace.dismissPrompt(); }}
    >
      {prompt.kind === 'delete' ? (
        <p>
          Delete <strong>{prompt.path}</strong>
          {prompt.entry === 'directory' && ' and everything in it'}? Only what is committed to git can be recovered.
        </p>
      ) : (
        <label>
          {title}
          <input ref={input} defaultValue={prompt.initial} required spellCheck={false} autoCapitalize="off" autoComplete="off" />
        </label>
      )}
      {'output' in prompt && prompt.output !== null && (
        <p>The rendered <strong>{prompt.output}</strong> will be deleted too.</p>
      )}
      {prompt.error !== null && <p role="alert">{prompt.error}</p>}
      <button ref={button} type="submit">{submit}</button>
      <button type="button" onClick={() => { workspace.dismissPrompt(); }}>Cancel</button>
    </form>
  );
}
