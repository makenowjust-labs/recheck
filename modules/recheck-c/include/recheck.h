#ifndef RECHECK_H
#define RECHECK_H

#ifdef __cplusplus
extern "C" {
#endif

/* Initializes the runtime, and returns zero on success. Call it once before the other functions. */
int ScalaNativeInit(void);

/* Checks the pattern of the request, and returns the response, which `recheck_free` frees, or NULL without memory.
 *
 * Both are JSON in UTF-8. The request is `{"source": ..., "flags": ..., "params": {...}}`, and the response is
 * `{"result": ...}` with the diagnostics or `{"error": {"message": ...}}`. */
char *recheck_check(const char *request);

void recheck_free(char *response);

#ifdef __cplusplus
}
#endif

#endif
