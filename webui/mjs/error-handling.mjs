// Seeded from ChatGPT, December, 2025
// Root-level error capture for both sync and async errors
const installRootErrorHandler = () => {

  const formatError = (err) => {
    if (err instanceof Error) {
      return `${err.name}: ${err.message}\n${err.stack || ""}`;
    }
    try {
      return JSON.stringify(err);
    } catch {
      return String(err);
    }
  }

  // Synchronous errors
  window.onerror = (message, source, lineno, colno, error) => {
    logn(formatError(error ?? message));
    return false; // allow default logging
  };

  // Unhandled promise rejections
  window.onunhandledrejection = (event) => {
    logn(formatError(event.reason));
  };
}

const testErrorHandling = () => {
  setTimeout(() => {
    throw new Error("Boom (sync via timer)");
  }, 0);

  setTimeout(() => {
    Promise.reject(new Error("Boom (async rejection)"));
  }, 0);
}
// testErrorHandling()
