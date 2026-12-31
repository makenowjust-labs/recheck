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

/* A token cancels the checks and the repairs that take it from another thread. Zero is no token. */
typedef uint64_t recheck_token;

recheck_token recheck_token_new(void);

/* Cancels the checks and the repairs taking the token, whose results have the error of the kind `cancel`. */
void recheck_token_cancel(recheck_token token);

/* Frees the token, which the running checks and repairs may still have. */
void recheck_token_free(recheck_token token);

/* A logger takes the messages in UTF-8, which are freed after the call, with the data given to `recheck_check` or
 * `recheck_repair`.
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
 * escape sequences, or lists their spots if `color` is zero. The response has `error` for invalid diagnostics. */
char *recheck_diagnostics_format(const char *diagnostics, int color);

/* Repairs the pattern of the request, and returns the response as `recheck_check` does.
 *
 * The request may also have `"keep"`, which tells what the repair keeps of the matches: `"all"` (the default),
 * `"named"`, `"match-range"`, `"match"`, or an array of capture numbers and names. `repaired` of the result and `text` of
 * its edits are also arrays of UTF-16 code units when they have a lone surrogate. */
char *recheck_repair(const char *request, recheck_token token, recheck_logger logger, void *data);

/* Formats the `result` of `recheck_repair` as the CLI shows it, and returns the response as `recheck_diagnostics_format`
 * does. The text highlights the diff by escape sequences, or lists its changes if `color` is zero. */
char *recheck_rx_format(const char *rx, int color);

void recheck_free(char *response);

#ifdef __cplusplus
}
#endif

#endif
