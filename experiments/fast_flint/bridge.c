#define PY_SSIZE_T_CLEAN
#include <Python.h>

extern int scan(const char *text, int n, int *ends);

static PyObject *split(PyObject *self, PyObject *line)
{
    int ends[4096];
    if (!PyUnicode_CheckExact(line) || !PyUnicode_IS_ASCII(line))
        Py_RETURN_NONE;
    Py_ssize_t n = PyUnicode_GET_LENGTH(line);
    if (n > 4096)
        Py_RETURN_NONE;
    const char *text = (const char *)PyUnicode_1BYTE_DATA(line);
    // The reference scanner validates nonstandard Q exponents.
    if (memchr(text, 'q', n) || memchr(text, 'Q', n))
        Py_RETURN_NONE;
    int count = scan(text, (int)n, ends);
    if (count < 0)
        Py_RETURN_NONE;
    PyObject *tokens = PyList_New(count);
    if (!tokens)
        return NULL;
    int start = 0;
    for (int i = 0; i < count; i++) {
        PyObject *token = PyUnicode_Substring(line, start, ends[i]);
        if (!token) {
            Py_DECREF(tokens);
            return NULL;
        }
        PyList_SET_ITEM(tokens, i, token);
        start = ends[i];
    }
    return tokens;
}

static PyMethodDef methods[] = {
    {"split", split, METH_O, NULL},
    {NULL, NULL, 0, NULL}
};
static struct PyModuleDef module = {
    PyModuleDef_HEAD_INIT, "_fast_flint", NULL, -1, methods
};
PyMODINIT_FUNC PyInit__fast_flint(void) { return PyModule_Create(&module); }
