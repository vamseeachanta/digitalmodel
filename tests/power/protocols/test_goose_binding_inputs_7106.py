"""validate_binding checks the subscriber's inputs against the dataset (F24, #7106).

``GOOSESubscriber.inputs`` is documented as the attribute names consumed from
the publisher's dataset. Before the fix, an input the dataset does not carry
passed the binding check.
"""

from __future__ import annotations

import pytest

from digitalmodel.power.protocols.iec61850_goose import (
    DAType,
    GOOSEControlBlock,
    GOOSEDataAttribute,
    GOOSEDataset,
    GOOSEPublisher,
    GOOSESubscriber,
    validate_binding,
)

DATASET_REF = "IED1/LLN0$DS_GOOSE1"


@pytest.fixture()
def publisher():
    return GOOSEPublisher(
        ied_name="IED1",
        access_point="AP1",
        logical_device="LD0",
        control_block=GOOSEControlBlock(
            cb_ref="IED1/LLN0$GO$gcb01", app_id=0x0001, conf_rev=1,
            dataset_ref=DATASET_REF, max_time_ms=1000, min_time_ms=4,
        ),
        dataset=GOOSEDataset(
            dataset_ref=DATASET_REF,
            attributes=[
                GOOSEDataAttribute("stVal", DAType.BOOLEAN, True),
                GOOSEDataAttribute("q", DAType.QUALITY, "good"),
            ],
        ),
    )


def subscriber(inputs):
    return GOOSESubscriber("IED2", 0x0001, DATASET_REF, inputs)


def test_inputs_carried_by_the_dataset_pass(publisher):
    assert validate_binding(publisher, subscriber(["stVal", "q"])) == {
        "pass": True, "issues": []}


def test_no_inputs_pass(publisher):
    assert validate_binding(publisher, subscriber([]))["pass"] is True


def test_input_missing_from_the_dataset_fails(publisher):
    result = validate_binding(publisher, subscriber(["stVal", "mag"]))
    assert result["pass"] is False
    assert result["issues"] == [
        f"input 'mag' is not an attribute of dataset '{DATASET_REF}'"]


def test_each_missing_input_is_listed_once_with_other_issues(publisher):
    sub = GOOSESubscriber("IED2", 0x0099, DATASET_REF, ["mag", "t", "mag"])
    issues = validate_binding(publisher, sub)["issues"]
    assert issues[0].startswith("app_id mismatch")
    assert issues[1:] == [
        f"input 'mag' is not an attribute of dataset '{DATASET_REF}'",
        f"input 't' is not an attribute of dataset '{DATASET_REF}'",
    ]
