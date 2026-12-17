import { spawnSync } from "child_process";
import path from "path";

const apiRoot = path.resolve(__dirname, "../../..");

function levelsLogged(script: string, logLevel: string): number[] {
  const result = spawnSync(
    path.join(apiRoot, "node_modules/.bin/tsx"),
    [path.join(apiRoot, "src/database", script)],
    {
      cwd: apiRoot,
      encoding: "utf8",
      timeout: 30000,
      env: {
        ...process.env,
        NODE_ENV: "production",
        LOG_LEVEL: logLevel,
        DATABASE_TYPE: "sqlite",
        DATABASE_URL: ":memory:",
      },
    },
  );
  expect(result.error).toBeUndefined();
  return result.stdout
    .split("\n")
    .filter((line) => line.startsWith("{"))
    .map((line) => (JSON.parse(line) as { level: number }).level);
}

describe("database script logging", () => {
  it.each(["migrate.ts", "seed.ts"])("%s follows LOG_LEVEL", (script) => {
    expect(levelsLogged(script, "info")).toContain(30);
    expect(levelsLogged(script, "error").every((level) => level >= 50)).toBe(
      true,
    );
  });
});
