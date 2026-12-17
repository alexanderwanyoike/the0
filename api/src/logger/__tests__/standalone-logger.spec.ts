import { spawnSync } from "child_process";
import path from "path";

// A child process, because the level and transport come from the
// environment when the logger module loads.
function logFrom(nodeEnv: string, logLevel: string): string {
  const script = `
    const { createStandaloneLogger } = require(${JSON.stringify(
      path.resolve(__dirname, "../standalone-logger.ts"),
    )});
    const logger = createStandaloneLogger("probe");
    logger.info("info line");
    logger.debug("debug line");
  `;
  const result = spawnSync(
    process.execPath,
    ["-r", require.resolve("ts-node/register/transpile-only"), "-e", script],
    {
      encoding: "utf8",
      timeout: 15000,
      env: { ...process.env, NODE_ENV: nodeEnv, LOG_LEVEL: logLevel },
    },
  );
  expect(result.error).toBeUndefined();
  expect(result.status).toBe(0);
  return result.stdout;
}

describe("standalone logger", () => {
  it("writes JSON at the configured level in production", () => {
    const lines = logFrom("production", "info").trim().split("\n");

    expect(lines).toHaveLength(1);
    expect(JSON.parse(lines[0])).toMatchObject({
      level: 30,
      name: "probe",
      msg: "info line",
    });
  });

  it("writes nothing below LOG_LEVEL", () => {
    expect(logFrom("production", "error")).toBe("");
  });

  it("writes readable lines in development", () => {
    const output = logFrom("development", "info");

    expect(output).toContain("info line");
    expect(output).not.toMatch(/^\{/m);
  });
});
