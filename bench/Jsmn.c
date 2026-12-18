#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#define JSMN_STRICT
#define JSMN_PARENT_LINKS
#include <jsmn.h>

typedef struct {
  jsmntok_t *tokens;
  unsigned int capacity;
} jsonl_jsmn_context;

static uint64_t hash_byte(uint64_t h, uint8_t b) {
  return (h ^ b) * UINT64_C(1099511628211);
}

static uint64_t hash_bytes(uint64_t h, const char *p, int n) {
  int i;
  for (i = 0; i < n; i++) {
    h = hash_byte(h, (uint8_t)p[i]);
  }
  return h;
}

static uint64_t hash_u32(uint64_t h, uint32_t x) {
  int i;
  for (i = 0; i < 4; i++) {
    h = hash_byte(h, (uint8_t)(x >> (8 * i)));
  }
  return h;
}

static uint64_t hash_u64(uint64_t h, uint64_t x) {
  int i;
  for (i = 0; i < 8; i++) {
    h = hash_byte(h, (uint8_t)(x >> (8 * i)));
  }
  return h;
}

static uint64_t hash_tag(uint64_t h, uint8_t tag) {
  return hash_byte(h, tag);
}

static uint64_t hash_scalar(uint64_t h, uint8_t tag, const char *p, int n) {
  h = hash_tag(h, tag);
  h = hash_u64(h, (uint64_t)n);
  return hash_bytes(h, p, n);
}

static uint8_t primitive_tag(const char *js, const jsmntok_t *t) {
  int n = t->end - t->start;
  const char *p = js + t->start;
  if (n == 4 && memcmp(p, "true", 4) == 0) return 7;
  if (n == 5 && memcmp(p, "false", 5) == 0) return 8;
  if (n == 4 && memcmp(p, "null", 4) == 0) return 9;
  if (n > 0 && (p[0] == '-' || (p[0] >= '0' && p[0] <= '9'))) return 6;
  return 10;
}

/*
 * Project native jsmn tokens to the common raw projection:
 * container open/close events, string/number spans, and literal values.
 * Commas/colons and native container extents are not part of this digest.
 */
static int project_token(const char *js, const jsmntok_t *tokens, int count,
                         int *index, uint64_t *digest, unsigned int *events) {
  const jsmntok_t *t;
  int i;
  if (*index < 0 || *index >= count) return -4;
  t = &tokens[*index];
  (*index)++;
  if (t->start < 0 || t->end < t->start) return -4;

  switch (t->type) {
  case JSMN_OBJECT:
  case JSMN_ARRAY: {
    uint8_t open = t->type == JSMN_OBJECT ? 1 : 3;
    uint8_t close = t->type == JSMN_OBJECT ? 2 : 4;
    int children = t->size;
    *digest = hash_tag(*digest, open);
    (*events)++;
    for (i = 0; i < children; i++) {
      int r;
      if (t->type == JSMN_OBJECT) {
        r = project_token(js, tokens, count, index, digest, events);
        if (r < 0) return r;
      }
      r = project_token(js, tokens, count, index, digest, events);
      if (r < 0) return r;
    }
    *digest = hash_tag(*digest, close);
    (*events)++;
    return 0;
  }
  case JSMN_STRING:
    *digest = hash_scalar(*digest, 5, js + t->start, t->end - t->start);
    (*events)++;
    return 0;
  case JSMN_PRIMITIVE: {
    uint8_t tag = primitive_tag(js, t);
    *digest = hash_scalar(*digest, tag, js + t->start, t->end - t->start);
    (*events)++;
    return 0;
  }
  default:
    return -4;
  }
}

jsonl_jsmn_context *jsonl_jsmn_create(unsigned int capacity) {
  jsonl_jsmn_context *ctx = malloc(sizeof(*ctx));
  if (ctx == NULL) return NULL;
  ctx->tokens = malloc((size_t)capacity * sizeof(*ctx->tokens));
  if (ctx->tokens == NULL) {
    free(ctx);
    return NULL;
  }
  ctx->capacity = capacity;
  return ctx;
}

void jsonl_jsmn_destroy(jsonl_jsmn_context *ctx) {
  if (ctx == NULL) return;
  free(ctx->tokens);
  free(ctx);
}

int jsonl_jsmn_count(const char *js, size_t len) {
  jsmn_parser parser;
  jsmn_init(&parser);
  return jsmn_parse(&parser, js, len, NULL, 0);
}

int jsonl_jsmn_run(jsonl_jsmn_context *ctx, const char *js, size_t len,
                   int include_span_digest, unsigned int *native_count,
                   unsigned int *event_count, uint64_t *common_digest,
                   uint64_t *span_digest) {
  jsmn_parser parser;
  uint64_t common = UINT64_C(14695981039346656037);
  uint64_t spans = UINT64_C(14695981039346656037);
  int count;
  int index = 0;
  int i;

  *native_count = 0;
  *event_count = 0;
  *common_digest = 0;
  *span_digest = 0;

  jsmn_init(&parser);
  count = jsmn_parse(&parser, js, len, ctx->tokens, ctx->capacity);
  if (count < 0) return count;

  if (include_span_digest) {
    for (i = 0; i < count; i++) {
      const jsmntok_t *t = &ctx->tokens[i];
      spans = hash_tag(spans, (uint8_t)t->type);
      spans = hash_u32(spans, (uint32_t)t->start);
      spans = hash_u32(spans, (uint32_t)t->end);
      spans = hash_u32(spans, (uint32_t)t->size);
      spans = hash_u32(spans, (uint32_t)t->parent);
    }
  }

  while (index < count) {
    int r = project_token(js, ctx->tokens, count, &index, &common, event_count);
    if (r < 0) return r;
  }

  *native_count = (unsigned int)count;
  *common_digest = common;
  *span_digest = spans;
  return count;
}
