/*
 * Thin GDAL/OGR shim for CadData.Gdal: read one vector layer with an attribute
 * filter, feature by feature, geometry reprojected to EPSG:4326 (lon/lat order)
 * and returned as GeoJSON text, attributes as strings. All memory returned to
 * Haskell is released with cad_free. Errors are written to err (NUL-terminated).
 */
#include <gdal.h>
#include <ogr_api.h>
#include <ogr_srs_api.h>
#include <cpl_conv.h>
#include <cpl_error.h>
#include <stdlib.h>
#include <string.h>

typedef struct cad_vec {
    GDALDatasetH ds;
    OGRLayerH layer;
    OGRCoordinateTransformationH ct; /* NULL when the layer is already lon/lat */
    OGRSpatialReferenceH dst;
    int nfields;
} cad_vec;

static void set_err(char *err, int errlen, const char *msg) {
    if (err && errlen > 0) {
        strncpy(err, msg ? msg : "unknown GDAL error", (size_t)errlen - 1);
        err[errlen - 1] = '\0';
    }
}

void cad_gdal_init(void) {
    static int done = 0;
    /* Errors are reported through err buffers, not printed. */
    if (!done) { GDALAllRegister(); CPLSetErrorHandler(CPLQuietErrorHandler); done = 1; }
}

cad_vec *cad_vec_open(const char *path, const char *where, char *err, int errlen) {
    cad_gdal_init();
    CPLErrorReset();
    GDALDatasetH ds = GDALOpenEx(path, GDAL_OF_VECTOR | GDAL_OF_READONLY, NULL, NULL, NULL);
    if (!ds) { set_err(err, errlen, CPLGetLastErrorMsg()[0] ? CPLGetLastErrorMsg() : "cannot open dataset"); return NULL; }
    if (GDALDatasetGetLayerCount(ds) < 1) { set_err(err, errlen, "dataset has no layers"); GDALClose(ds); return NULL; }
    OGRLayerH layer = GDALDatasetGetLayer(ds, 0);
    if (where && where[0] && OGR_L_SetAttributeFilter(layer, where) != OGRERR_NONE) {
        set_err(err, errlen, CPLGetLastErrorMsg()[0] ? CPLGetLastErrorMsg() : "bad attribute filter");
        GDALClose(ds);
        return NULL;
    }
    cad_vec *v = calloc(1, sizeof(cad_vec));
    if (!v) { set_err(err, errlen, "out of memory"); GDALClose(ds); return NULL; }
    v->ds = ds;
    v->layer = layer;
    v->nfields = OGR_FD_GetFieldCount(OGR_L_GetLayerDefn(layer));
    OGRSpatialReferenceH src = OGR_L_GetSpatialRef(layer);
    if (src) {
        v->dst = OSRNewSpatialReference(NULL);
        OSRImportFromEPSG(v->dst, 4326);
        OSRSetAxisMappingStrategy(v->dst, OAMS_TRADITIONAL_GIS_ORDER);
        if (!OSRIsSame(src, v->dst)) {
            OGRSpatialReferenceH srcc = OSRClone(src);
            OSRSetAxisMappingStrategy(srcc, OAMS_TRADITIONAL_GIS_ORDER);
            v->ct = OCTNewCoordinateTransformation(srcc, v->dst);
            OSRDestroySpatialReference(srcc);
            if (!v->ct) {
                set_err(err, errlen, "cannot build transformation to EPSG:4326");
                OSRDestroySpatialReference(v->dst);
                GDALClose(ds);
                free(v);
                return NULL;
            }
        }
    }
    return v;
}

int cad_vec_field_count(cad_vec *v) { return v->nfields; }

/* Field name, owned by GDAL: valid while the dataset is open. */
char *cad_vec_field_name(cad_vec *v, int i) {
    return (char *)OGR_Fld_GetNameRef(OGR_FD_GetFieldDefn(OGR_L_GetLayerDefn(v->layer), i));
}

/*
 * Next feature: 1 and fills geojson (geometry only, or NULL if none) and
 * fields[0..nfields-1] (NULL for unset/null fields); 0 at the end; -1 on error.
 * Every non-NULL string must be freed with cad_free.
 */
int cad_vec_next(cad_vec *v, char **geojson, char **fields, char *err, int errlen) {
    CPLErrorReset();
    OGRFeatureH f = OGR_L_GetNextFeature(v->layer);
    if (!f) {
        if (CPLGetLastErrorType() >= CE_Failure) { set_err(err, errlen, CPLGetLastErrorMsg()); return -1; }
        return 0;
    }
    *geojson = NULL;
    OGRGeometryH g = OGR_F_GetGeometryRef(f);
    if (g) {
        OGRGeometryH c = OGR_G_Clone(g);
        if (v->ct && OGR_G_Transform(c, v->ct) != OGRERR_NONE) {
            OGR_G_DestroyGeometry(c);
            OGR_F_Destroy(f);
            set_err(err, errlen, "geometry transformation failed");
            return -1;
        }
        char *j = OGR_G_ExportToJson(c);
        OGR_G_DestroyGeometry(c);
        if (j) { *geojson = strdup(j); CPLFree(j); }
    }
    for (int i = 0; i < v->nfields; i++) {
        fields[i] = (OGR_F_IsFieldSetAndNotNull(f, i)) ? strdup(OGR_F_GetFieldAsString(f, i)) : NULL;
    }
    OGR_F_Destroy(f);
    return 1;
}

void cad_vec_close(cad_vec *v) {
    if (!v) return;
    if (v->ct) OCTDestroyCoordinateTransformation(v->ct);
    if (v->dst) OSRDestroySpatialReference(v->dst);
    if (v->ds) GDALClose(v->ds);
    free(v);
}

void cad_free(char *p) { free(p); }
