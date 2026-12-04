import assert from "node:assert/strict";
import test from "node:test";
import {
  defaultConstantTimeCheck,
  defaultDiagnosticsDelay,
  maximumDiagnosticsDelay,
  minimumDiagnosticsDelay,
  readSettings,
  toInitializationOptions
} from "../src/settings.ts";

/** The `get` of a VS Code configuration, over a plain object. */
function configuration(values = {}) {
  return {
    get(section) {
      return values[section];
    }
  };
}

test("an empty configuration gives the documented defaults", () => {
  assert.deepEqual(readSettings(configuration()), {
    serverPath: "",
    serverArgs: [],
    diagnosticsDelay: defaultDiagnosticsDelay,
    constantTimeCheck: defaultConstantTimeCheck
  });
});

test("every setting is read and repaired", () => {
  const settings = readSettings(
    configuration({
      "server.path": "  /usr/local/bin/jasmin-lsp  ",
      "server.args": ["--stdio", 7, "--log", null],
      "diagnostics.delay": 500,
      "constantTime.check": "off"
    })
  );

  assert.deepEqual(settings, {
    serverPath: "/usr/local/bin/jasmin-lsp",
    serverArgs: ["--stdio", "--log"],
    diagnosticsDelay: 500,
    constantTimeCheck: "off"
  });
});

test("the diagnostics delay is rounded and kept inside the supported range", () => {
  const cases = [
    [49.6, 50],
    [minimumDiagnosticsDelay, minimumDiagnosticsDelay],
    [249.4, 249],
    [499.6, 500],
    [maximumDiagnosticsDelay, maximumDiagnosticsDelay],
    [1000.4, maximumDiagnosticsDelay],
    [5000, maximumDiagnosticsDelay],
    [-5, minimumDiagnosticsDelay]
  ];

  for (const [value, expected] of cases) {
    const settings = readSettings(configuration({"diagnostics.delay": value}));
    assert.equal(settings.diagnosticsDelay, expected, `delay ${value}`);
  }
});

test("a diagnostics delay that is not a finite number falls back to the default", () => {
  for (const value of [Number.NaN, Number.POSITIVE_INFINITY, "300", null, {}]) {
    const settings = readSettings(configuration({"diagnostics.delay": value}));
    assert.equal(settings.diagnosticsDelay, defaultDiagnosticsDelay);
  }
});

test("the constant-time setting is auto or off, and anything else is auto", () => {
  assert.equal(defaultConstantTimeCheck, "auto");
  for (const value of ["auto", "off"]) {
    const settings = readSettings(configuration({"constantTime.check": value}));
    assert.equal(settings.constantTimeCheck, value);
  }
  for (const value of ["Off", "on", "", true, false, 0, null, {}]) {
    const settings = readSettings(configuration({"constantTime.check": value}));
    assert.equal(settings.constantTimeCheck, defaultConstantTimeCheck, `value ${String(value)}`);
  }
});

test("a setting of the wrong type falls back to its default", () => {
  const settings = readSettings(
    configuration({"server.path": 42, "server.args": "--stdio"})
  );

  assert.equal(settings.serverPath, "");
  assert.deepEqual(settings.serverArgs, []);
});

test("the initialization options carry the delay, the constant-time setting and nothing else", () => {
  const settings = readSettings(
    configuration({
      "server.path": "/usr/local/bin/jasmin-lsp",
      "server.args": ["--stdio"],
      "diagnostics.delay": 120,
      "constantTime.check": "off",
      arch: "armv8",
      include: {libjade: "/src/libjade"}
    })
  );

  assert.deepEqual(toInitializationOptions(settings), {
    diagnostics: {delay: 120},
    constantTime: {check: "off"}
  });
});

test("the delay is nested, with no flat twin beside it", () => {
  const options = toInitializationOptions(readSettings(configuration({"diagnostics.delay": 700})));

  assert.deepEqual(options.diagnostics, {delay: 700});
  assert.equal(
    Object.hasOwn(options, "diagnosticsDelay"),
    false,
    "the server reads diagnostics.delay; a flat name would be a second wire shape"
  );
});

test("the constant-time setting is nested, with no flat twin beside it", () => {
  const options = toInitializationOptions(readSettings(configuration({"constantTime.check": "off"})));

  assert.deepEqual(options.constantTime, {check: "off"});
  assert.equal(Object.hasOwn(options, "constantTimeCheck"), false);
  assert.equal(Object.hasOwn(options, "constantTime.check"), false);
});

test("the server receives repaired values, not the raw settings", () => {
  const settings = readSettings(
    configuration({"diagnostics.delay": 2000, "constantTime.check": "never"})
  );

  assert.deepEqual(toInitializationOptions(settings), {
    diagnostics: {delay: maximumDiagnosticsDelay},
    constantTime: {check: "auto"}
  });
});
