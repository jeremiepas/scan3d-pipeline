#!/usr/bin/env python3
"""ArUco marker detection for scan3d-pipeline (OpenCV 4.13, cv2.aruco.ArucoDetector).

    scan3d-aruco.py DICTIONARY IMAGE_DIR

Detects the markers of every image of IMAGE_DIR and prints one line per detected marker:

    <image name> <id> x1 y1 x2 y2 x3 y3 x4 y4

The corners are in pixels, clockwise as OpenCV gives them. DICTIONARY is the name of a predefined
dictionary, for example DICT_4X4_50. The Haskell library runs it through System.Process.Argv,
never a shell.
"""

import os
import sys

IMAGE_EXTENSIONS = (".jpg", ".jpeg", ".png", ".bmp", ".tif", ".tiff")


def main(argv):
    if len(argv) != 2:
        print("usage: scan3d-aruco.py DICTIONARY IMAGE_DIR", file=sys.stderr)
        return 2
    name, directory = argv
    import cv2  # imported late so that the usage message works without it

    dictionary_id = getattr(cv2.aruco, name, None)
    if not isinstance(dictionary_id, int):
        print("scan3d-aruco: unknown ArUco dictionary " + name, file=sys.stderr)
        return 2
    detector = cv2.aruco.ArucoDetector(
        cv2.aruco.getPredefinedDictionary(dictionary_id), cv2.aruco.DetectorParameters()
    )
    for image_name in sorted(os.listdir(directory)):
        if not image_name.lower().endswith(IMAGE_EXTENSIONS):
            continue
        image = cv2.imread(os.path.join(directory, image_name), cv2.IMREAD_GRAYSCALE)
        if image is None:
            print("scan3d-aruco: cannot read " + image_name, file=sys.stderr)
            return 1
        corners, ids, _rejected = detector.detectMarkers(image)
        if ids is None:
            continue
        for marker_corners, marker_id in zip(corners, ids.flatten()):
            values = " ".join(repr(float(v)) for v in marker_corners.reshape(-1))
            print("%s %d %s" % (image_name, marker_id, values))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
