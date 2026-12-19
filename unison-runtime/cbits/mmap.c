// Memory-mapped files: IO.mmap.read, IO.mmap.write, IO.mmap.create and
// PinnedByteArray.flush (Unison.Runtime.Borrowed,
// unison-runtime/src/Unison/Runtime/PrimitiveArray/README.md), on POSIX systems and Windows.
//
// A mapping is the whole file. One opened for reading is private: writes
// to it stay in the process (copy-on-write) and never reach the file. One
// opened for writing, or created, is shared: writes go to the file. An
// empty file is a mapping of no bytes at no address (the systems refuse to
// map nothing).
//
// unison_mmap_close frees the mapping, and is a ForeignPtr's finalizer: the
// mapping goes when nothing refers to it.

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef struct {
  void *addr;
  int64_t size;
  // Windows: the file, kept for FlushFileBuffers when the mapping is shared
  void *file;
} unison_mmap;

enum { UM_READ = 0, UM_WRITE = 1, UM_CREATE = 2 };

#if defined(_WIN32)

#include <windows.h>

static int64_t last_error(void) { return (int64_t)GetLastError(); }

unison_mmap *unison_mmap_open(const char *path, int64_t mode, int64_t size, int64_t *err) {
  *err = 0;
  int wlen = MultiByteToWideChar(CP_UTF8, 0, path, -1, NULL, 0);
  if (wlen <= 0) { *err = last_error(); return NULL; }
  wchar_t *wpath = malloc((size_t)wlen * sizeof(wchar_t));
  if (!wpath) { *err = ERROR_NOT_ENOUGH_MEMORY; return NULL; }
  MultiByteToWideChar(CP_UTF8, 0, path, -1, wpath, wlen);
  DWORD access = mode == UM_READ ? GENERIC_READ : GENERIC_READ | GENERIC_WRITE;
  DWORD disposition = mode == UM_CREATE ? OPEN_ALWAYS : OPEN_EXISTING;
  HANDLE f = CreateFileW(wpath, access, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, NULL, disposition,
                         FILE_ATTRIBUTE_NORMAL, NULL);
  free(wpath);
  if (f == INVALID_HANDLE_VALUE) { *err = last_error(); return NULL; }
  LARGE_INTEGER len;
  if (mode == UM_CREATE) {
    len.QuadPart = size;
    if (!SetFilePointerEx(f, len, NULL, FILE_BEGIN) || !SetEndOfFile(f)) {
      *err = last_error();
      CloseHandle(f);
      return NULL;
    }
  } else if (!GetFileSizeEx(f, &len)) {
    *err = last_error();
    CloseHandle(f);
    return NULL;
  }
  unison_mmap *m = calloc(1, sizeof *m);
  if (!m) { *err = ERROR_NOT_ENOUGH_MEMORY; CloseHandle(f); return NULL; }
  m->size = (int64_t)len.QuadPart;
  if (m->size > 0) {
    HANDLE map = CreateFileMappingW(f, NULL, mode == UM_READ ? PAGE_WRITECOPY : PAGE_READWRITE, 0, 0, NULL);
    if (!map) { *err = last_error(); CloseHandle(f); free(m); return NULL; }
    m->addr = MapViewOfFile(map, mode == UM_READ ? FILE_MAP_COPY : FILE_MAP_WRITE, 0, 0, 0);
    // (the view keeps the mapping object)
    CloseHandle(map);
    if (!m->addr) { *err = last_error(); CloseHandle(f); free(m); return NULL; }
  }
  if (mode == UM_READ) CloseHandle(f);
  else m->file = f;
  return m;
}

int64_t unison_mmap_flush(unison_mmap *m) {
  if (!m->addr) return 0;
  if (!FlushViewOfFile(m->addr, 0)) return last_error();
  if (m->file && !FlushFileBuffers((HANDLE)m->file)) return last_error();
  return 0;
}

void unison_mmap_close(unison_mmap *m) {
  if (!m) return;
  if (m->addr) UnmapViewOfFile(m->addr);
  if (m->file) CloseHandle((HANDLE)m->file);
  free(m);
}

void unison_mmap_error(int64_t code, char *buf, int64_t len) {
  DWORD n = FormatMessageA(FORMAT_MESSAGE_FROM_SYSTEM | FORMAT_MESSAGE_IGNORE_INSERTS, NULL, (DWORD)code, 0, buf,
                           (DWORD)len, NULL);
  if (n == 0) snprintf(buf, (size_t)len, "error %lld", (long long)code);
  // (without the line break the system ends its messages with)
  while (n > 0 && (buf[n - 1] == '\n' || buf[n - 1] == '\r')) buf[--n] = 0;
}

#else

#include <errno.h>
#include <fcntl.h>
#include <sys/mman.h>
#include <sys/stat.h>
#include <unistd.h>

unison_mmap *unison_mmap_open(const char *path, int64_t mode, int64_t size, int64_t *err) {
  *err = 0;
  int flags = mode == UM_READ ? O_RDONLY : mode == UM_WRITE ? O_RDWR : O_RDWR | O_CREAT;
  int fd = open(path, flags | O_CLOEXEC, 0666);
  if (fd < 0) { *err = errno; return NULL; }
  int64_t len;
  if (mode == UM_CREATE) {
    if (ftruncate(fd, (off_t)size) != 0) { *err = errno; close(fd); return NULL; }
    len = size;
  } else {
    struct stat st;
    if (fstat(fd, &st) != 0) { *err = errno; close(fd); return NULL; }
    len = (int64_t)st.st_size;
  }
  unison_mmap *m = calloc(1, sizeof *m);
  if (!m) { *err = ENOMEM; close(fd); return NULL; }
  m->size = len;
  if (len > 0) {
    void *p = mmap(NULL, (size_t)len, PROT_READ | PROT_WRITE, mode == UM_READ ? MAP_PRIVATE : MAP_SHARED, fd, 0);
    if (p == MAP_FAILED) { *err = errno; close(fd); free(m); return NULL; }
    m->addr = p;
  }
  // (the mapping keeps the file)
  close(fd);
  return m;
}

int64_t unison_mmap_flush(unison_mmap *m) {
  if (!m->addr) return 0;
  return msync(m->addr, (size_t)m->size, MS_SYNC) == 0 ? 0 : errno;
}

void unison_mmap_close(unison_mmap *m) {
  if (!m) return;
  if (m->addr) munmap(m->addr, (size_t)m->size);
  free(m);
}

void unison_mmap_error(int64_t code, char *buf, int64_t len) {
  snprintf(buf, (size_t)len, "%s", strerror((int)code));
}

#endif

void *unison_mmap_addr(unison_mmap *m) { return m->addr; }
int64_t unison_mmap_size(unison_mmap *m) { return m->size; }
