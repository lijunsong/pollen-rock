import type { Settings } from '../core/settings';
import type { Store } from '../core/store';
import { useStore } from './useStore';

export function SettingsPanel({ settings }: { settings: Store<Settings> }) {
  const { deleteOutput } = useStore(settings);
  return (
    <details className="settings">
      <summary>Settings</summary>
      <label>
        <input
          type="checkbox"
          checked={deleteOutput}
          onChange={(event) => { settings.update({ deleteOutput: event.target.checked }); }}
        />
        Renaming or deleting a source also deletes the file rendered from it
      </label>
    </details>
  );
}
