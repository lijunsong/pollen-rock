import { useEffect, useRef } from 'react';
import { stem } from '../core/paths';
import type { Prompt, Workspace } from '../core/workspace';

const TEXT: Record<Prompt['kind'], { label: string; submit: string }> = {
  newFile: { label: 'Path of the new file', submit: 'Create' },
  newDirectory: { label: 'Path of the new folder', submit: 'Create' },
  move: { label: 'New name or path', submit: 'Rename' },
};

export function PathPrompt({ prompt, workspace }: { prompt: Prompt; workspace: Workspace }) {
  const input = useRef<HTMLInputElement>(null);
  useEffect(() => {
    const { from, to } = stem(prompt.initial);
    input.current?.focus();
    input.current?.setSelectionRange(from, to);
  }, [prompt.initial]);

  const { label, submit } = TEXT[prompt.kind];
  return (
    <form
      className="prompt"
      onSubmit={(event) => {
        event.preventDefault();
        if (input.current) void workspace.answer(input.current.value);
      }}
      onKeyDown={(event) => { if (event.key === 'Escape') workspace.dismissPrompt(); }}
    >
      <label>
        {label}
        <input ref={input} defaultValue={prompt.initial} required spellCheck={false} autoCapitalize="off" autoComplete="off" />
      </label>
      {prompt.error !== null && <p role="alert">{prompt.error}</p>}
      <button type="submit">{submit}</button>
      <button type="button" onClick={() => { workspace.dismissPrompt(); }}>Cancel</button>
    </form>
  );
}
