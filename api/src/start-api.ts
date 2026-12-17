import { INestApplication, ValidationPipe } from "@nestjs/common";
import { ConfigService } from "@nestjs/config";
import { Logger as NestLogger } from "nestjs-pino";
import { Logger } from "pino";
import {
  setupSwagger,
  SWAGGER_JSON_PATH,
  SWAGGER_UI_PATH,
} from "@/swagger/swagger.setup";

/** Everything startApi needs from outside, so tests can run startup with fakes. */
export interface StartApiDependencies {
  logger: Logger;
  env: NodeJS.ProcessEnv;
  runMigrations: () => Promise<void>;
  createApp: () => Promise<INestApplication>;
  exit: (code: number) => void;
}

async function start({
  logger: bootstrapLogger,
  env,
  runMigrations,
  createApp,
  exit,
}: StartApiDependencies): Promise<void> {
  if (!env.JWT_SECRET) {
    bootstrapLogger.fatal(
      "FATAL: JWT_SECRET environment variable is not set. " +
        "The API cannot start without a secure JWT secret. " +
        "Set JWT_SECRET in your environment before starting the server.",
    );
    exit(1);
    return;
  }

  bootstrapLogger.info("Running database migrations...");
  await runMigrations();
  bootstrapLogger.info("Database migrations completed");

  const app = await createApp();

  const logger = app.get(NestLogger);
  app.useLogger(logger);

  app.enableCors({
    origin: env.FRONTEND_URL || "http://localhost:3001",
    credentials: true,
  });

  app.useGlobalPipes(
    new ValidationPipe({
      whitelist: true,
      forbidNonWhitelisted: true,
      transform: true,
    }),
  );

  const docsEnabled = setupSwagger(app, app.get(ConfigService));

  const port = env.PORT || 3000;
  await app.listen(port, "0.0.0.0");

  logger.log(`the0 API started on port ${port}`);
  if (docsEnabled) {
    logger.log(
      `API docs at /${SWAGGER_UI_PATH}, OpenAPI spec at /${SWAGGER_JSON_PATH}`,
    );
  }
}

export async function startApi(
  dependencies: StartApiDependencies,
): Promise<void> {
  try {
    await start(dependencies);
  } catch (error: unknown) {
    dependencies.logger.error({ err: error }, "Failed to start the0 API");
    dependencies.exit(1);
  }
}
