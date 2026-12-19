"""File listing utilities for legacy catenary riser input/output."""

import glob
import os


def fileList(data):
    fileList = []
    cwd = os.getcwd()
    os.chdir(os.path.join(cwd, data["Folder"]))
    for file in glob.glob(data["FileNameFilter"]):
        fileList.append(os.path.join(os.getcwd(), file))
    os.chdir(cwd)

    return fileList
