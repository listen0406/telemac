#!/usr/bin/env python3
""" Handling shapefile to extract polygon """

def read_shape_data(shape_file):
    """
    Extract a polygon from a shape file

    @param shape_file (string) Name of the shape file

    @return (list) The list representing the polygon (list of 2-uple)
    """
    import data_manip.formats.shapefile as shapefile
    shape = shapefile.Reader(shape_file)
    res = []
    #first feature of the shapefile
    for feature in shape.shapeRecords():
        first = feature.shape.__geo_interface__
        if first['type'] != ("LineString") and first['type'] != ("Polygon"):
            raise Exception("No linestring or Polygon in shapefile")

        if first['type'] == ("LineString"):
            res.append(list(first['coordinates']))
        elif first['type'] == ("Polygon"):
            res.append(list(first['coordinates'][0][:-1]))
    return res
