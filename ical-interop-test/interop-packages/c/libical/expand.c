/* Implements the [ref:ExpansionProtocol]. */
#include <libical/ical.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static void respond_error(const char *message) {
  printf("E%s", message);
}

static void print_start(struct icaltimetype start, int zoned) {
  if (zoned) {
    start = icaltime_convert_to_zone(start, icaltimezone_get_utc_timezone());
  }
  puts(icaltime_as_ical_string(start));
}

static void expand_event(icalcomponent *event, struct icaltimetype limit) {
  icalproperty *rrule = icalcomponent_get_first_property(event, ICAL_RRULE_PROPERTY);
  struct icaltimetype start = icalcomponent_get_dtstart(event);
  if (rrule == NULL || icaltime_is_null_time(start)) {
    respond_error("libical dropped the DTSTART or the RRULE");
    return;
  }
  struct icalrecurrencetype *rule = icalproperty_get_rrule(rrule);
  /* libical looks for the next instance until the end of the rule, or until the
   * last year that it supports, however late that is.
   * The margin is for the difference between local time and UTC. */
  struct icaltimetype end = limit;
  icaltime_adjust(&end, 2, 0, 0, 0);
  if (icaltime_is_null_time(rule->until) || icaltime_compare(end, rule->until) < 0) {
    rule->until = end;
  }
  icalrecur_iterator *iterator = icalrecur_iterator_new(rule, start);
  if (iterator == NULL) {
    respond_error(icalerror_strerror(icalerrno));
    return;
  }
  int zoned = start.zone != NULL;
  putchar('O');
  /* libical leaves out a DTSTART that does not match the rule, but it is always
   * the first instance. */
  print_start(start, zoned);
  for (struct icaltimetype next = icalrecur_iterator_next(iterator);
       !icaltime_is_null_time(next) && icaltime_compare_date_only(next, limit) <= 0;
       next = icalrecur_iterator_next(iterator)) {
    print_start(next, zoned);
  }
  icalrecur_iterator_free(iterator);
}

static void expand(const char *request) {
  char limit[9] = {0};
  memcpy(limit, request, strnlen(request, 8));
  icalcomponent *calendar = icalparser_parse_string(strstr(request, "\r\n") + 2);
  icalcomponent *event =
      calendar == NULL ? NULL : icalcomponent_get_first_component(calendar, ICAL_VEVENT_COMPONENT);
  if (event == NULL) {
    respond_error("libical found no event");
  } else {
    expand_event(event, icaltime_from_string(limit));
  }
  if (calendar != NULL) {
    icalcomponent_free(calendar);
  }
}

int main(void) {
  char *request = NULL;
  size_t capacity = 0;
  while (getdelim(&request, &capacity, '\0', stdin) != -1) {
    expand(request);
    putchar('\0');
    fflush(stdout);
  }
  free(request);
  return 0;
}
