/* Implements the [ref:EchoProtocol]. */
#include <libical/ical.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static void respond(char kind, const char *body) {
  fputc(kind, stdout);
  fputs(body, stdout);
  fputc('\0', stdout);
  fflush(stdout);
}

/* libical records what it cannot parse as X-LIC-ERROR properties instead of
 * failing. */
static int collect_errors(icalcomponent *component, char *errors, size_t size) {
  int count = 0;
  for (icalproperty *p = icalcomponent_get_first_property(component, ICAL_XLICERROR_PROPERTY);
       p != NULL;
       p = icalcomponent_get_next_property(component, ICAL_XLICERROR_PROPERTY)) {
    size_t used = strlen(errors);
    snprintf(errors + used, size - used, "%s\n", icalproperty_get_xlicerror(p));
    count++;
  }
  for (icalcomponent *c = icalcomponent_get_first_component(component, ICAL_ANY_COMPONENT);
       c != NULL;
       c = icalcomponent_get_next_component(component, ICAL_ANY_COMPONENT)) {
    count += collect_errors(c, errors, size);
  }
  return count;
}

static void echo(const char *request) {
  icalcomponent *calendar = icalparser_parse_string(request);
  if (calendar == NULL) {
    respond('E', icalerror_strerror(icalerrno));
    return;
  }
  static char errors[65536];
  errors[0] = '\0';
  if (collect_errors(calendar, errors, sizeof(errors)) > 0) {
    respond('E', errors);
  } else {
    char *rendered = icalcomponent_as_ical_string_r(calendar);
    respond('O', rendered);
    free(rendered);
  }
  icalcomponent_free(calendar);
}

int main(void) {
  size_t capacity = 1 << 16;
  size_t length = 0;
  char *buffer = malloc(capacity);
  int c;
  while ((c = getchar()) != EOF) {
    if (length + 1 >= capacity) {
      capacity *= 2;
      buffer = realloc(buffer, capacity);
    }
    if (c == '\0') {
      buffer[length] = '\0';
      echo(buffer);
      length = 0;
    } else {
      buffer[length++] = (char)c;
    }
  }
  free(buffer);
  return 0;
}
