"""Build outputs/aiz_map.qgz, a ready-to-open QGIS project over outputs/aiz_map.gpkg, and a preview PNG.

Run with QGIS's own Python (not the project's Python), after scripts/export_gis.py:

    "C:/Program Files/QGIS 3.34.11/bin/python-qgis-ltr.bat" scripts/make_qgis_project.py

The project uses relative paths, so the outputs folder can be moved or shared as a whole. Layers keep
the default styles stored in the GeoPackage; an OpenStreetMap basemap sits underneath.
"""
from __future__ import annotations

import sys
from pathlib import Path

from qgis.core import (QgsApplication, QgsCoordinateReferenceSystem, QgsCoordinateTransform, QgsMapRendererParallelJob,
                       QgsMapSettings, QgsProject, QgsRasterLayer, QgsRectangle, QgsVectorLayer)
from qgis.PyQt.QtCore import QSize
from qgis.PyQt.QtGui import QColor

OUT = Path(__file__).resolve().parents[1] / "outputs"
GPKG = OUT / "aiz_map.gpkg"
LAYERS = [  # top to bottom in the layer panel
    ("focal_zones", "Focal industrial zones (top 3 per shortlisted candidate)", True),
    ("substations_ge230kv", "Substations >= 230 kV", False),
    ("industrial_clusters", "Industrial-land clusters (OSM, >= 20 ac)", False),
    ("candidates", "AIZ candidates by priority tier", True),
]


def main() -> int:
    qgs = QgsApplication([], False)
    qgs.initQgis()
    project = QgsProject.instance()
    project.setCrs(QgsCoordinateReferenceSystem("EPSG:3857"))
    project.setTitle("AIZ Landscape Assessment — national pilot")
    ok = True
    loaded = {}
    for name, title, visible in reversed(LAYERS):
        lyr = QgsVectorLayer(f"{GPKG}|layername={name}", title, "ogr")
        if not lyr.isValid():
            print(f"INVALID layer {name}")
            ok = False
            continue
        rtype = lyr.renderer().type() if lyr.renderer() else None
        print(f"{name}: {lyr.featureCount()} features, renderer={rtype}")
        if name == "candidates" and rtype != "categorizedSymbol":
            print("  default style was not applied")
            ok = False
        loaded[name] = lyr
    basemap = QgsRasterLayer("type=xyz&url=https://tile.openstreetmap.org/{z}/{x}/{y}.png&zmax=19&zmin=0",
                             "OpenStreetMap", "wms")
    if basemap.isValid():
        project.addMapLayer(basemap)
    for name, title, visible in reversed(LAYERS):
        if name in loaded:
            project.addMapLayer(loaded[name])
            project.layerTreeRoot().findLayer(loaded[name].id()).setItemVisibilityChecked(visible)
    # lower-48 view
    to3857 = QgsCoordinateTransform(QgsCoordinateReferenceSystem("EPSG:4326"),
                                    QgsCoordinateReferenceSystem("EPSG:3857"), project)
    ext = to3857.transformBoundingBox(QgsRectangle(-125.5, 24.0, -66.5, 49.8))
    project.viewSettings().setDefaultViewExtent(
        __import__("qgis.core", fromlist=["QgsReferencedRectangle"]).QgsReferencedRectangle(ext, project.crs()))
    project.writeEntry("Paths", "/Absolute", False)
    project.write(str(OUT / "aiz_map.qgz"))
    print(f"wrote {OUT / 'aiz_map.qgz'}")

    # preview render (vector layers only, no network)
    ms = QgsMapSettings()
    ms.setLayers([loaded[n] for n, _, v in LAYERS if n in loaded and n in ("candidates", "focal_zones")])
    ms.setDestinationCrs(QgsCoordinateReferenceSystem("EPSG:5070"))
    to5070 = QgsCoordinateTransform(QgsCoordinateReferenceSystem("EPSG:4326"),
                                    QgsCoordinateReferenceSystem("EPSG:5070"), project)
    ms.setExtent(to5070.transformBoundingBox(QgsRectangle(-124.8, 24.3, -66.9, 49.5)))
    ms.setOutputSize(QSize(1600, 1000))
    ms.setBackgroundColor(QColor(255, 255, 255))
    job = QgsMapRendererParallelJob(ms)
    job.start()
    job.waitForFinished()
    job.renderedImage().save(str(OUT / "aiz_map_preview.png"), "png")
    print(f"wrote {OUT / 'aiz_map_preview.png'}")
    qgs.exitQgis()
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(main())
