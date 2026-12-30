#!/usr/bin/env python3
"""Mesh cleaning steps of scan3d-pipeline, one MeshLab filter per call (pymeshlab 2025.7).

    scan3d-mesh.py decimate --targetfacenum N INPUT OUTPUT
    scan3d-mesh.py orient INPUT OUTPUT
    scan3d-mesh.py close --maxholesize N INPUT OUTPUT

Each call reads INPUT, applies one filter and writes OUTPUT. The Haskell library runs it through
System.Process.Argv, never a shell.
"""

import argparse
import sys


def decimate(ms, args):
    # meshing_decimation_quadric_edge_collapse, parameter TargetFaceNum.
    ms.meshing_decimation_quadric_edge_collapse(targetfacenum=args.targetfacenum)


def orient(ms, _args):
    # meshing_re_orient_faces_coherently: one consistent winding on every connected piece.
    ms.meshing_re_orient_faces_coherently()


def close(ms, args):
    # meshing_close_holes, parameter MaxHoleSize: the most edges on the boundary of a hole to fill.
    ms.meshing_close_holes(maxholesize=args.maxholesize)


def parser():
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    sub = p.add_subparsers(dest="step", required=True)
    d = sub.add_parser("decimate", help="quadric edge collapse decimation")
    d.add_argument("--targetfacenum", type=int, required=True, help="target number of faces")
    d.set_defaults(run=decimate)
    o = sub.add_parser("orient", help="re-orient the faces coherently")
    o.set_defaults(run=orient)
    c = sub.add_parser("close", help="fill the holes up to a boundary size")
    c.add_argument("--maxholesize", type=int, required=True, help="most boundary edges of a hole to fill")
    c.set_defaults(run=close)
    for s in (d, o, c):
        s.add_argument("input")
        s.add_argument("output")
    return p


def main(argv):
    args = parser().parse_args(argv)
    if args.step == "decimate" and args.targetfacenum < 1:
        print("scan3d-mesh: --targetfacenum must be at least 1", file=sys.stderr)
        return 2
    if args.step == "close" and args.maxholesize < 1:
        print("scan3d-mesh: --maxholesize must be at least 1", file=sys.stderr)
        return 2
    import pymeshlab  # imported late so that --help works without it

    ms = pymeshlab.MeshSet()
    ms.load_new_mesh(args.input)
    args.run(ms, args)
    ms.save_current_mesh(args.output)
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
