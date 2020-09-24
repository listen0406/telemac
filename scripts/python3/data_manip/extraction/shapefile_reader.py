#!/usr/bin/env python3
""" Handling shapefile to extract polygon """

from utils.exceptions import TelemacException


def read_shape_epsg(shape_file):
    """
    Extract a polygon from a shape file

    @param shape_file (string) Name of the shape file

    @return (str) the EPSG code

    """
    epsg = ''
    try:
        import fiona
    except ImportError:
        print('=> Information: fiona Python package is not available')
        print('   EPSG code cannot be recovered from Telemac')
        return epsg

    c = fiona.open(shape_file, 'r')
    if 'init' in c.crs:
        epsg = c.crs['init']

    return epsg


def read_shape_data(shape_file, get_names=False):
    """
    Extract polygons or their names from a shape file

    @param shape_file (string) Name of the shape file
    @param get_names (boolean) If True returns the name of each shape

    @return (list) The list representing the polygon (list of 2-uple)
    """
    import data_manip.formats.shapefile as shapefile
    from os import path

    isfiona = True
    try:
        import fiona
    except ImportError:
        print('=> Information: fiona Python package is not available')
        print('   Telemac shapefile implementation will be used instead')
        isfiona = False

    if isfiona:
        ext = shape_file.split('.')[1]
        c = fiona.open(shape_file, 'r')
        if ext in ('shp', 'geojson', 'json'):
            if get_names:
                names = []
                for k in range(len(c)):
                    obj = c[k]['properties']
                    if 'Name' in obj:
                        names.append(obj['Name'])
                    else:
                        names.append(None)
                return names
            else:
                res = []
                for k in range(len(c)):
                    obj = c[k]['geometry']
                    if obj is None:
                        continue
                    res.append(obj['coordinates'])
                return res
        elif ext in ('gpkg', 'dxf'):
            if get_names:
                names = []
                for obj in c:
                    if 'Name' in obj['properties']:
                        names.append(obj['properties']['Name'])
                    else:
                        names.append(None)
                return names
            else:
                res = []
                for obj in c:
                    if obj['geometry'] is None:
                        continue
                    res.append(obj['geometry']['coordinates'])
                return res
    else:
        if get_names:
            root, _ = path.splitext(shape_file)
            shape = shapefile.Reader(shape_file, dbf=root+'.dbf')
        else:
            shape = shapefile.Reader(shape_file)

        if get_names:
            names = []
            for record in shape.iterRecords():
                if record != [None]:
                    names.append(record[1])
            return names
        else:
            res = []
            # first feature of the shapefile
            for feature in shape.shapeRecords():
                first = feature.shape.__geo_interface__
                if first['type'] not in [("LineString"), ("Polygon"),
                                         ("Point")]:
                    raise TelemacException(
                            "No linestring or Polygon or Point in shapefile\n"
                            "type: {} not handled".format(first['type']))

                if first['type'] == ("LineString"):
                    res.append(list(first['coordinates']))
                elif first['type'] == ("Polygon"):
                    res.append(list(first['coordinates'][0][:-1]))
                elif first['type'] == ("Point"):
                    res.append(list(first['coordinates']))
            return res
        
def write_shape_txt(polys, filename):
    """
    Write some polygones in a txt file 

    @param polys(list) list of the polygones to write
    @param filename(str) name of the file to save 

    """
    file=open(filename,'w')
    file.write("{}\n".format(len(polys)))
    for i in range(len(polys)):
        file.write("{} ".format(len(polys[i])))
    file.write("\n")
    for poly in polys:
        for i in range(len(poly)): 
            file.write("{} {} \n".format(poly[i][0], poly[i][1]))
    file.close()

def write_shape_i2s(polys, filename):
    """
    Write some polygones in a txt file 

    @param polys(list) list of the polygones to write
    @param filename(str) name of the file to save 

    """
    file=open(filename,'w')
    file.write(":EndHeader\n")
    for poly in polys:
        file.write("{} {} \n".format(len(poly),42.))
        for i in range(len(poly)): 
            file.write("{} {} \n".format(poly[i][0], poly[i][1]))
        file.write("{} {} \n".format(poly[0][0], poly[0][1]))
    file.close()
