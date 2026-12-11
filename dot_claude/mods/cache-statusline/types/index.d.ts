export type Ttl = "5m" | "1h";

export type Snapshot = {
  /** When the main conversation's cache expires, in `$.clock.now()`'s milliseconds. */
  expiresAt: number | null;
  ttl: Ttl;
  model: string | null;
  /** The tokens the next request caches again if the cache is cold. */
  contextTokens: number;
  /** The conversation was rewritten (a compaction, cleared tool results) after the last response. */
  rewritten: boolean;
  /** Why the last main-thread request wrote the cache again; null when it read the cache. */
  missCauses: string[] | null;
};

export type Rgb = readonly [number, number, number];

/** ~/.claude/statusline-palette.json, which the statusLine command reads too. */
export type Palette = {
  colors: { green: Rgb; yellow: Rgb; red: Rgb; gray: Rgb; gold: Rgb };
  thresholds: { warn: number; critical: number };
  barCells: number;
  separator: string;
};

declare module "claude-code" {
  interface PluginState {
    "cache-statusline": {
      snapshot: Shaped<Snapshot>;
      palette: Palette | null;
      tick: number;
    };
  }
}
