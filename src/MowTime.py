from datetime import datetime, timedelta, timezone
from MowErrors import ThrowValueError
from MowTypes import Token
import time


class TimeModule:
  def __init__(self):
    self._started_ns = None
    self.attributes = {
      "TIME": self.current_time,
      "WAIT": time.sleep,
      "STOPWATCH": self.stopwatch,
    }
    for selector in ("H", "M", "S", "m", "Y", "T", "D", "LTZ", "UTZ"):
      self.attributes[selector] = selector

  def current_time(self, *parameters, Token: Token = Token("MODULE", [])):
    fields = []
    template = None
    format_mode = "FULL"
    mode_given = False
    zone = None
    zone_given = False
    selectors = {
      "H": "hour", "M": "minute", "S": "second", "m": "microsecond",
      "Y": "year", "T": "month", "D": "day",
    }
    for parameter in parameters:
      if isinstance(parameter, str) and parameter in selectors:
        if template is not None:
          raise ValueError("TIME cannot mix a format string with separate selectors")
        fields.append(parameter)
        continue
      if isinstance(parameter, str) and parameter in ("FULL", "TRIMMED"):
        if template is None:
          raise ValueError("TIME format mode requires a format string")
        if mode_given:
          raise ValueError("TIME accepts only one format mode")
        format_mode = parameter
        mode_given = True
        continue
      if type(parameter) is int or (isinstance(parameter, str) and parameter in ("LTZ", "UTZ")):
        if zone_given:
          raise ValueError("TIME accepts only one timezone")
        zone_given = True
        if type(parameter) is int:
          if not -23 <= parameter <= 23:
            raise ValueError("TIME timezone offset must be between -23 and 23 hours")
          zone = timezone(timedelta(hours=parameter))
        elif parameter == "UTZ":
          zone = timezone.utc
        continue
      if isinstance(parameter, str) and any(char in selectors for char in parameter):
        if template is not None or fields:
          raise ValueError("TIME accepts one format string or separate selectors")
        template = parameter
        continue
      raise ValueError("TIME expects FULL, TRIMMED, H, M, S, m, Y, T, D, LTZ, UTZ or an integer timezone")

    # Read the clock once so fields remain consistent across date boundaries
    now = datetime.now(timezone.utc).astimezone(zone)
    if template is not None:
      widths = {"Y": 4, "T": 2, "D": 2, "H": 2, "M": 2, "S": 2, "m": 3}
      values = {}
      for field, attribute in selectors.items():
        value = getattr(now, attribute) // (1000 if field == "m" else 1)
        values[field] = str(value).zfill(widths[field]) if format_mode == "FULL" and field in widths else str(value)
      return "".join(values.get(char, char) for char in template)
    return [getattr(now, selectors[field]) // (1000 if field == "m" else 1) for field in fields]

  def stopwatch(self, action):
    if isinstance(action, str):
      if action not in ("START", "STOP", "READ"):
        raise ValueError("STOPWATCH expects START/STOP/READ or TRUE/FALSE (1/0)")
      start = action == "START"
    elif type(action) in (bool, int) and action in (0, 1):
      start = bool(action)
    else:
      raise ValueError("STOPWATCH expects START/STOP/READ or TRUE/FALSE (1/0)")

    if start:
      if self._started_ns is not None:
        raise ValueError("STOPWATCH is already running")
      self._started_ns = time.perf_counter_ns()
      return None
    if self._started_ns is None:
      raise ValueError("STOPWATCH must be started before it can be read or stopped")

    elapsed_ms = (time.perf_counter_ns() - self._started_ns) // 1_000_000
    if action != "READ":
      self._started_ns = None
    parts = []
    for unit_ms in (86_400_000, 3_600_000, 60_000, 1000):
      value, elapsed_ms = divmod(elapsed_ms, unit_ms)
      if value or parts:
        parts.append(value)
    parts.append(elapsed_ms)
    return parts
