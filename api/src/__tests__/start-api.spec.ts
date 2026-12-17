import { INestApplication } from "@nestjs/common";
import pino from "pino";
import { Writable } from "stream";
import { startApi } from "@/start-api";

type Failure = "secret" | "migration" | "listen";

interface LogRecord {
  level: number;
  msg: string;
  err?: { type: string; message: string; stack: string };
}

// Steps, log lines and exit go on one timeline. The fake exit returns, unlike
// process.exit, so only the order shows that nothing runs after it.
async function runStartup(failure?: Failure) {
  const timeline: string[] = [];
  const records: LogRecord[] = [];
  const sink = new Writable({
    write(chunk: Buffer, _encoding, done) {
      const record = JSON.parse(chunk.toString()) as LogRecord;
      records.push(record);
      timeline.push(`log ${record.msg}`);
      done();
    },
  });
  const app = {
    get: () => ({ log() {}, get: (): undefined => undefined }),
    useLogger() {},
    enableCors() {},
    useGlobalPipes() {},
    listen() {
      if (failure === "listen") throw new Error("listen failed");
      timeline.push("listen");
    },
  };

  await startApi({
    logger: pino({ name: "bootstrap" }, sink),
    env: { JWT_SECRET: failure === "secret" ? "" : "test-startup-secret" },
    runMigrations: () => {
      timeline.push("migrate");
      if (failure === "migration") throw new Error("migration failed");
      return Promise.resolve();
    },
    createApp: () => {
      timeline.push("create app");
      return Promise.resolve(app as unknown as INestApplication);
    },
    exit: (code) => {
      timeline.push(`exit ${code}`);
    },
  });

  return { timeline, records };
}

describe("API startup", () => {
  it("runs migrations before it creates the app, then listens", async () => {
    const { timeline, records } = await runStartup();

    expect(timeline).toEqual([
      "log Running database migrations...",
      "migrate",
      "log Database migrations completed",
      "create app",
      "listen",
    ]);
    expect(records.every(({ level }) => level === 30)).toBe(true);
  });

  it("logs a fatal line and exits before migrations when JWT_SECRET is not set", async () => {
    const { timeline, records } = await runStartup("secret");

    expect(timeline).toEqual([
      expect.stringMatching(/^log FATAL: JWT_SECRET/) as string,
      "exit 1",
    ]);
    expect(records[0].level).toBe(60);
  });

  it.each([
    {
      failure: "migration" as const,
      before: ["log Running database migrations...", "migrate"],
    },
    {
      failure: "listen" as const,
      before: [
        "log Running database migrations...",
        "migrate",
        "log Database migrations completed",
        "create app",
      ],
    },
  ])(
    "logs the error and then exits when the $failure step fails",
    async ({ failure, before }) => {
      const { timeline, records } = await runStartup(failure);

      expect(timeline).toEqual([
        ...before,
        "log Failed to start the0 API",
        "exit 1",
      ]);
      expect(records[records.length - 1]).toMatchObject({
        level: 50,
        err: {
          type: "Error",
          message: `${failure} failed`,
          stack: expect.any(String) as string,
        },
      });
    },
  );

  it.each([undefined, "secret", "migration", "listen"] as const)(
    "keeps the JWT secret out of the log (%s case)",
    async (failure) => {
      const { records } = await runStartup(failure);

      expect(JSON.stringify(records)).not.toContain("test-startup-secret");
    },
  );
});
