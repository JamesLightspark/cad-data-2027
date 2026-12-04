#ifndef CAD_GDAL_H
#define CAD_GDAL_H
typedef struct cad_vec cad_vec;
void cad_gdal_init(void);
cad_vec *cad_vec_open(const char *path, const char *where, char *err, int errlen);
int cad_vec_field_count(cad_vec *v);
char *cad_vec_field_name(cad_vec *v, int i);
int cad_vec_next(cad_vec *v, char **geojson, char **fields, char *err, int errlen);
void cad_vec_close(cad_vec *v);
void cad_free(char *p);
#endif
