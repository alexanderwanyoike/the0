import pino, { Logger } from "pino";
import { requestLogging } from "./logger.module";

// For code that logs before Nest starts or without Nest (bootstrap, the
// migrate and seed scripts), so its level and format match the app logger.
export function createStandaloneLogger(name: string): Logger {
  return pino({
    name,
    level: requestLogging.level,
    transport: requestLogging.transport,
  });
}
