import "dotenv/config";
import { ValidationPipe } from "@nestjs/common";
import { ConfigService } from "@nestjs/config";
import { NestFactory } from "@nestjs/core";
import { Logger } from "nestjs-pino";
import pino from "pino";
import { AppModule } from "./app.module";
import { runMigrations } from "./database/migrate";
import { requestLogging } from "./logger/logger.module";
import {
  setupSwagger,
  SWAGGER_JSON_PATH,
  SWAGGER_UI_PATH,
} from "./swagger/swagger.setup";

const bootstrapLogger = pino({
  name: "bootstrap",
  level: requestLogging.level,
  transport: requestLogging.transport,
});

async function bootstrap() {
  // Fail fast if JWT_SECRET is not configured
  if (!process.env.JWT_SECRET) {
    bootstrapLogger.fatal(
      "FATAL: JWT_SECRET environment variable is not set. " +
        "The API cannot start without a secure JWT secret. " +
        "Set JWT_SECRET in your environment before starting the server.",
    );
    process.exit(1);
  }

  // Run database migrations before starting the application
  bootstrapLogger.info("Running database migrations...");
  await runMigrations();
  bootstrapLogger.info("Database migrations completed");

  const app = await NestFactory.create(AppModule, { bufferLogs: true });

  // Use Pino logger
  const logger = app.get(Logger);
  app.useLogger(logger);

  // Enable CORS for OSS version
  app.enableCors({
    origin: process.env.FRONTEND_URL || "http://localhost:3001",
    credentials: true,
  });

  // Global validation pipe
  app.useGlobalPipes(
    new ValidationPipe({
      whitelist: true,
      forbidNonWhitelisted: true,
      transform: true,
    }),
  );

  const docsEnabled = setupSwagger(app, app.get(ConfigService));

  const port = process.env.PORT || 3000;
  await app.listen(port, "0.0.0.0");

  logger.log(`the0 API started on port ${port}`);
  if (docsEnabled) {
    logger.log(
      `API docs at /${SWAGGER_UI_PATH}, OpenAPI spec at /${SWAGGER_JSON_PATH}`,
    );
  }
}

bootstrap().catch((error: unknown) => {
  bootstrapLogger.error({ err: error }, "Failed to start the0 API");
  process.exit(1);
});
