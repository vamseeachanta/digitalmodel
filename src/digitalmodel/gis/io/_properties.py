"""Flatten feature attributes without displacing geometry columns."""


def _properties(properties: dict, reserved: set[str]) -> dict:
    result = {}
    for key, value in properties.items():
        if key in reserved:
            key = "property_" + key
            while key in reserved or key in properties or key in result:
                key = "property_" + key
        result[key] = value
    return result
