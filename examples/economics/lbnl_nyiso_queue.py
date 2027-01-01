"""Check the NYISO queue against Berkeley Lab's May 2026 release.

Download LBNL_Ix_Queue_Data_File_thru2025.xlsx from https://emp.lbl.gov/queues.
Run with the file and its actual retrieval date, for example

    python examples/economics/lbnl_nyiso_queue.py LBNL_Ix_Queue_Data_File_thru2025.xlsx 2026-12-26

The reference run used a public mirror retrieved 2026-12-26. The reader
pins those bytes. Identity with the publisher's copy is assumed.
The proposed 50 MW is assumed. Headroom is not established because
the workbook supplies no site transfer study.
"""

import argparse
from collections import Counter

from digitalmodel.economics.interconnection_queue_screen import (
    interconnection_queue_screen,
    read_lbnl_nyiso_queue,
)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("workbook")
    parser.add_argument("retrieval_date")
    args = parser.parse_args()
    data = read_lbnl_nyiso_queue(args.workbook, retrieval_date=args.retrieval_date)

    # Sheet 02, B9, D9 and F9 cover all NYISO states.
    counts = Counter(row["status"] for row in data["queue_entries"])
    if counts != {"active": 190, "operational": 215, "withdrawn": 1531}:
        raise ValueError(f"NYISO counts disagree with sheet 02 row 9: {counts}")

    wind = interconnection_queue_screen("NYISO", "NY", 50, "Offshore Wind", **data)
    # Sheet 03 rows 14744, 14772, 14976, 15600 and 15618 sum to
    # 816 + 880 + 44 + 1321 + 1310 = 4371 MW. Sheet 09 D524 reports GW.
    if wind["active_entries"] != 5 or wind["active_mw"] / 1000 != 4.371:
        raise ValueError("Offshore wind capacity disagrees with sheet 09 D524")
    if wind["study_durations_days"] != [972, 1078, 1566] or wind["median_study_duration_days"] != 1078:
        raise ValueError("Offshore wind queue-to-agreement dates disagree with sheet 03")

    solar = interconnection_queue_screen("NYISO", "Cortland", 50, "Solar", **data)
    # Sheet 03 rows 14401, 14631, 14725, 14774, 15839 and 15962.
    # Four withdrawals among five exits. Median = (520 + 4758) / 2 days.
    if solar["withdrawal_share_of_exited"] != 4 / 5 or solar["median_study_duration_days"] != 2639:
        raise ValueError("Cortland solar results disagree with the hand calculation")

    print(data["queue_basis"], "retrieved", data["retrieval_date"])
    print("NYISO requests", dict(counts))
    for result in (wind, solar):
        print(result["state_or_county"], result["resource_type"], result["active_mw"], "active MW,",
              result["median_study_duration_days"], "median days,", result["withdrawal_share_of_exited"],
              "withdrawn share of exits,", result["headroom_flag"])
        for warning in result["warnings"]:
            print(warning)
    print("Screening result. Verify with a qualified engineer before use.")


if __name__ == "__main__":
    main()
