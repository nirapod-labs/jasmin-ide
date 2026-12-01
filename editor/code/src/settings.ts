/**
 * The part of the workspace configuration the extension reads.
 *
 * It is a plain interface rather than the VS Code type so that the mapping
 * from settings to the server's options can be tested with Node alone.
 */
export interface ConfigurationReader {
  /** Returns the value of one dotted setting, or undefined when it is unset. */
  get(section: string): unknown;
}

/** The configuration section every setting lives under. */
export const configurationSection = "jasminIde";

/** The delay in milliseconds before the server checks a file again. */
export const defaultDiagnosticsDelay = 250;

/** The shortest diagnostics delay the server accepts. */
export const minimumDiagnosticsDelay = 50;

/** The longest diagnostics delay the server accepts. */
export const maximumDiagnosticsDelay = 1000;

/** The settings the extension reads at start-up. */
export interface JasminSettings {
  readonly serverPath: string;
  readonly serverArgs: readonly string[];
  readonly diagnosticsDelay: number;
}

/** What the server receives in the `initialize` request's initializationOptions. */
export interface InitializationOptions {
  readonly diagnostics: DiagnosticsOptions;
}

/** The diagnostics section of those options: the one setting it carries. */
export interface DiagnosticsOptions {
  readonly delay: number;
}

/**
 * Reads the `jasminIde` settings and repairs values that are out of range or
 * of the wrong type, so a malformed settings file never stops the server from
 * starting.
 */
export function readSettings(configuration: ConfigurationReader): JasminSettings {
  return {
    serverPath: readString(configuration, "server.path", "").trim(),
    serverArgs: readStringArray(configuration, "server.args"),
    diagnosticsDelay: readDiagnosticsDelay(configuration)
  };
}

/**
 * Maps the settings onto the options of the `initialize` request. The delay
 * is nested as `diagnostics.delay`, the name the server reads and the shape
 * the Zed extension sends.
 */
export function toInitializationOptions(settings: JasminSettings): InitializationOptions {
  return {
    diagnostics: {delay: settings.diagnosticsDelay}
  };
}

function readString(
  configuration: ConfigurationReader,
  section: string,
  fallback: string
): string {
  const value = configuration.get(section);
  return typeof value === "string" ? value : fallback;
}

function readStringArray(
  configuration: ConfigurationReader,
  section: string
): readonly string[] {
  const value = configuration.get(section);
  if (!Array.isArray(value)) {
    return [];
  }
  return value.filter((item): item is string => typeof item === "string");
}

function readDiagnosticsDelay(configuration: ConfigurationReader): number {
  const value = configuration.get("diagnostics.delay");
  if (typeof value !== "number" || !Number.isFinite(value)) {
    return defaultDiagnosticsDelay;
  }
  return Math.min(maximumDiagnosticsDelay, Math.max(minimumDiagnosticsDelay, Math.round(value)));
}
