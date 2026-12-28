#include <stddef.h>

typedef void (*recheck_logger)(const char *message, size_t length, void *data);

void recheck_call_logger(recheck_logger logger, const char *message, size_t length, void *data) {
  logger(message, length, data);
}
