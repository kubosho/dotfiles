export type Ttl = "5m" | "1h" | "off";

export type ColdReason = "model-switch" | "compact";

export type Snapshot = {
  cacheStartedAt: number | null;
  model: string | null;
  contextTokens: number;
  ttl: Ttl;
  coldReason: ColdReason | null;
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
