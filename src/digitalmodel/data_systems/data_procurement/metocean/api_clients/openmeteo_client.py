# ABOUTME: Open-Meteo marine weather forecast client for global ocean conditions
# ABOUTME: Streaming, date-based queries for 16-day marine weather forecasts

"""
Open-Meteo Client
=================

FREE marine weather forecast API (global coverage).

Data Coverage:
- Temporal: 16-day forecast, hourly resolution
- Spatial: Global ocean, 0.05° × 0.05° grid
- Parameters: Waves (Hs, direction, period), Wind (10m, 80m, 120m), Current

API: https://marine-api.open-meteo.com/v1/marine for waves and currents, and
https://api.open-meteo.com/v1/forecast for wind, which the marine service does not have.
Authentication: None (public FREE API)
Rate Limit: None (unlimited, fair use)

Critical: JSON streaming with date-based queries - NO file storage!
"""

import logging
from math import isfinite
from typing import Dict, Any, Iterator
from datetime import datetime, timedelta, timezone
from ...common.base_client import BaseAPIClient

logger = logging.getLogger(__name__)

MARINE_URL = "https://marine-api.open-meteo.com/v1"
FORECAST_URL = "https://api.open-meteo.com/v1"


class OpenMeteoClient(BaseAPIClient):
    """
    Open-Meteo marine weather forecast client.

    Retrieves 16-day marine forecasts via streaming JSON (date-based queries).

    Example:
        client = OpenMeteoClient()
        for record in client.query_by_date(
            start_date=datetime.now(),
            end_date=datetime.now() + timedelta(days=7),
            location={"lat": 29.5, "lon": -88.5}
        ):
            print(f"Forecast Hs: {record['wave_height']} m")
            # Data discarded after use
    """

    _VARIABLE_MAP = {
        "wave_height": "wave_height",
        "wave_direction": "wave_direction",
        "wave_period": "wave_period",
        "wind_speed_10m": "wind_speed_10m",
        "wind_speed_80m": "wind_speed_80m",
        "wind_speed_120m": "wind_speed_120m",
        "current_speed": "ocean_current_velocity",
        "current_direction": "ocean_current_direction"
    }

    def __init__(self, **kwargs):
        """
        Initialize Open-Meteo client.

        No authentication required (FREE public API).
        """
        auth_config = {'method': 'none'}

        super().__init__(
            base_url=MARINE_URL,
            auth_config=auth_config,
            rate_limit=None,  # Unlimited (fair use)
            **kwargs
        )

        logger.info("Initialized OpenMeteoClient (Marine Forecast)")

    def get(self, endpoint: str, params: Dict[str, Any] = None, stream: bool = False):
        """Send a "forecast" request to the weather host, all others to the marine host."""
        if endpoint != "forecast":
            return super().get(endpoint, params=params, stream=stream)
        response = self.session.get(f"{FORECAST_URL}/forecast", params=params,
                                    timeout=self.timeout, stream=stream)
        response.raise_for_status()
        return response

    def query_by_date(self, start_date: datetime, end_date: datetime,
                      location: Dict[str, float],
                      parameters: list = None,
                      **kwargs) -> Iterator[Dict[str, Any]]:
        """
        Query Open-Meteo marine forecast for date range (streaming, zero storage).

        Args:
            start_date: Start date/time
            end_date: End date/time (max 16 days from now)
            location: Geographic location (lat, lon)
            parameters: Marine parameters to retrieve:
                - "wave_height" (Hs, m)
                - "wave_direction" (degrees)
                - "wave_period" (s)
                - "wind_speed_10m" (m/s)
                - "wind_speed_80m" (m/s)
                - "wind_speed_120m" (m/s)
                - "current_speed" (m/s)
                - "current_direction" (degrees)
            **kwargs: Additional parameters

        Yields:
            Marine forecast records (streaming, not stored)

        Note: Open-Meteo provides up to 16-day forecasts only
        """
        parameters = parameters or ["wave_height", "wind_speed_10m"]

        # The request is in UTC days; a time without a zone is taken as UTC.
        start_date, end_date = (
            d if d.tzinfo is None else d.astimezone(timezone.utc).replace(tzinfo=None)
            for d in (start_date, end_date))

        # Check date range (max 16 days)
        max_forecast_date = datetime.now(timezone.utc).replace(tzinfo=None) + timedelta(days=16)
        if end_date > max_forecast_date:
            logger.warning(f"Open-Meteo supports max 16-day forecast, truncating end_date")
            end_date = max_forecast_date

        logger.info(f"Querying Open-Meteo for {location} from {start_date} to {end_date}")

        params = {
            "latitude": location['lat'],
            "longitude": location['lon'],
            "start_date": start_date.strftime("%Y-%m-%d"),
            "end_date": end_date.strftime("%Y-%m-%d"),
            "timezone": "UTC",
            # Applies to wind and to ocean currents; the default is km/h.
            "wind_speed_unit": "ms",
        }
        wind = [p for p in parameters if self._variable(p).startswith("wind_speed")]
        marine = [p for p in parameters if p not in wind]
        # Read and check every response before delivering any record.
        parts = [self._read_hourly(endpoint, params, names)
                 for endpoint, names in (("marine", marine), ("forecast", wind)) if names]
        data, timestamps, requested_arrays = parts[0]
        for _, other_times, other_arrays in parts[1:]:
            if other_times != timestamps:
                raise ValueError("Open-Meteo marine and wind hourly.time must match")
            requested_arrays = {**requested_arrays, **other_arrays}
        yield from self._records(data, timestamps, parameters, requested_arrays)

    def _variable(self, parameter: str) -> str:
        """Return the provider's name for a parameter."""
        return self._VARIABLE_MAP.get(parameter, parameter)

    def _read_hourly(self, endpoint: str, params: Dict[str, Any], parameters: list):
        """
        Request hourly arrays from one Open-Meteo service and check them.

        Args:
            endpoint: "marine" for waves and currents, "forecast" for wind
            params: Location, dates and units
            parameters: Original parameter names

        Returns:
            Response object, timestamps and the arrays by original parameter name

        Raises:
            ValueError: Malformed hourly times or requested samples.
        """
        variables = ",".join(self._variable(p) for p in parameters)
        data = self.get(endpoint, params={**params, "hourly": variables}).json()

        # Validate the complete response before delivering any weather inputs.
        if not isinstance(data, dict) or not isinstance(data.get('hourly'), dict):
            raise ValueError("Open-Meteo hourly must be an object")
        hourly = data['hourly']
        times = hourly.get('time')
        if not isinstance(times, list):
            raise ValueError("Open-Meteo hourly.time must be an array")

        timestamps = []
        for i, time_str in enumerate(times):
            try:
                timestamps.append(datetime.fromisoformat(time_str))
            except (TypeError, ValueError) as exc:
                raise ValueError(
                    f"Open-Meteo hourly.time has an invalid timestamp at index {i}"
                ) from exc

        requested_arrays = {}
        for param in parameters:
            variable = self._VARIABLE_MAP.get(param, param)
            samples = hourly.get(variable)
            if not isinstance(samples, list):
                raise ValueError(f"Open-Meteo hourly.{variable} must be an array")
            if len(samples) != len(times):
                raise ValueError(
                    f"Open-Meteo hourly.{variable} must contain {len(times)} "
                    f"samples to match hourly.time; got {len(samples)}"
                )
            for i, sample in enumerate(samples):
                # JSON integers are finite; booleans are not weather samples.
                if (isinstance(sample, bool)
                        or not isinstance(sample, (int, float))
                        or (isinstance(sample, float) and not isfinite(sample))):
                    raise ValueError(
                        f"Open-Meteo hourly.{variable} must contain finite numeric "
                        f"samples; invalid sample at index {i}"
                        + (" (no data: on land, or outside the dates covered)"
                           if sample is None else "")
                    )
            requested_arrays[param] = samples
        return data, timestamps, requested_arrays

    @staticmethod
    def _records(data, timestamps, parameters, requested_arrays) -> Iterator[Dict[str, Any]]:
        """Yield one record per hour, with the location of the wave grid point."""
        for i, timestamp in enumerate(timestamps):
            record = {
                'timestamp': timestamp,
                'latitude': data['latitude'],
                'longitude': data['longitude']
            }

            # Add forecast parameters
            for param in parameters:
                record[param] = requested_arrays[param][i]

            yield record

    def get_historical(self, start_date: datetime, end_date: datetime,
                      location: Dict[str, float],
                      **kwargs) -> Iterator[Dict[str, Any]]:
        """
        Get recent past marine data from the same services.

        Dates outside the period that Open-Meteo keeps raise ValueError. For longer
        records use ERA5Client or NOAAClient.

        Args:
            start_date: Start date
            end_date: End date
            location: Location (lat, lon)

        Yields:
            Historical marine records
        """
        yield from self.query_by_date(start_date, end_date, location, parameters=[
            "wave_height", "wave_direction", "wave_period", "wind_speed_10m"])
