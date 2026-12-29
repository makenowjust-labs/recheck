#ifndef RECHECK_H
#define RECHECK_H

#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

/* Initializes the runtime, and returns zero on success. Call it once before the other functions. */
int ScalaNativeInit(void);

/* Returns the version of recheck, which is not freed. */
const char *recheck_version(void);

/* A token cancels the checks that take it from another thread. Zero is no token. */
typedef uint64_t recheck_token;

recheck_token recheck_token_new(void);

/* Cancels the checks taking the token, whose results have the error of the kind `cancel`. */
void recheck_token_cancel(recheck_token token);

/* Frees the token, which the running checks may still have. */
void recheck_token_free(recheck_token token);

/* A logger takes the messages in UTF-8, which are freed after the call, with the data given to `recheck_check`.
 *
 * A message ends with a NUL, which `length` does not count, but it may have other ones. */
typedef void (*recheck_logger)(const char *message, size_t length, void *data);

/* Checks the pattern of the request, and returns the response, which `recheck_free` frees, or NULL without memory.
 *
 * Both are JSON in UTF-8. The request is `{"source": ..., "flags": ..., "params": {...}}`, and the response is
 * `{"result": ...}` with the diagnostics or `{"error": {"message": ...}}`. `source`, `flags` and `message` are arrays of
 * UTF-16 code units instead of strings when they have a lone surrogate.
 *
 * The check calls the logger on the current thread, unless it is NULL. */
char *recheck_check(const char *request, recheck_token token, recheck_logger logger, void *data);

/* Formats diagnostics as the CLI shows them, and returns the response, which `recheck_free` frees, or NULL without memory.
 *
 * It takes the `result` of `recheck_check`, and `result` of its response is the text, which highlights the hotspots by
 * escape sequences unless `color` is zero. The response has `error` for invalid diagnostics. */
char *recheck_format(const char *diagnostics, int color);

void recheck_free(char *response);

#ifdef __cplusplus
}
#endif

#endif
