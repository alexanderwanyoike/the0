import { INestApplication } from "@nestjs/common";
import pino from "pino";
import { Writable } from "stream";
import { startApi } from "@/start-api";

type Failure = "secret" | "migration" | "listen";

interface LogRecord {
  level: number;
  name: string;
  msg: string;
  err?: { type: string; message: string; stack: string };
}

async function runStartup(failure?: Failure) {
  const steps: string[] = [];
  const records: LogRecord[] = [];
  const sink = new Writable({
    write(chunk: Buffer, _encoding, done) {
      records.push(JSON.parse(chunk.toString()) as LogRecord);
      done();
    },
  });
  const exit = jest.fn();
  const app = {
    get: () => ({ log() {}, get: (): undefined => undefined }),
    useLogger() {},
    enableCors() {},
    useGlobalPipes() {},
    listen() {
      if (failure === "listen") throw new Error("listen failed");
      steps.push("listen");
    },
  };

  await startApi({
    logger: pino({ name: "bootstrap" }, sink),
    env: { JWT_SECRET: failure === "secret" ? "" : "test-startup-secret" },
    runMigrations: () => {
      steps.push("migrate");
      if (failure === "migration") throw new Error("migration failed");
      return Promise.resolve();
    },
    createApp: () => Promise.resolve(app as unknown as INestApplication),
    exit,
  });

  return { steps, records, exit };
}

describe("API startup", () => {
  it("runs migrations before it listens", async () => {
    const { steps, records, exit } = await runStartup();

    expect(steps).toEqual(["migrate", "listen"]);
    expect(records.map(({ level, msg }) => ({ level, msg }))).toEqual([
      { level: 30, msg: "Running database migrations..." },
      { level: 30, msg: "Database migrations completed" },
    ]);
    expect(exit).not.toHaveBeenCalled();
  });

  it("stops before migrations when JWT_SECRET is not set", async () => {
    const { steps, records, exit } = await runStartup("secret");

    expect(steps).toEqual([]);
    expect(records).toHaveLength(1);
    expect(records[0]).toMatchObject({
      level: 60,
      msg: expect.stringContaining("JWT_SECRET") as string,
    });
    expect(exit).toHaveBeenCalledWith(1);
  });

  it.each(["migration", "listen"] as const)(
    "logs the error and exits when the %s step fails",
    async (failure) => {
      const { records, exit } = await runStartup(failure);

      expect(records[records.length - 1]).toMatchObject({
        level: 50,
        msg: "Failed to start the0 API",
        err: {
          type: "Error",
          message: `${failure} failed`,
          stack: expect.any(String) as string,
        },
      });
      expect(exit).toHaveBeenCalledWith(1);
    },
  );

  it("keeps the JWT secret out of the log", async () => {
    const { records } = await runStartup();

    expect(JSON.stringify(records)).not.toContain("test-startup-secret");
  });
});
