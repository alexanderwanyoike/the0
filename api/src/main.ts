import "dotenv/config";
import { NestFactory } from "@nestjs/core";
import { AppModule } from "./app.module";
import { runMigrations } from "./database/migrate";
import { createStandaloneLogger } from "./logger/standalone-logger";
import { startApi } from "./start-api";

void startApi({
  logger: createStandaloneLogger("bootstrap"),
  env: process.env,
  runMigrations,
  createApp: () => NestFactory.create(AppModule, { bufferLogs: true }),
  exit: (code) => process.exit(code),
});
