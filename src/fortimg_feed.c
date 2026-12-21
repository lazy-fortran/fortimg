/*
 * fortimg_feed.c - bytes handed from the thread that makes them to one that
 * uses them while more are made (a PNG's rows while its data inflates).
 *
 * fortimg_feed_start runs work(data) on a new thread, NULL where there is
 * none (the caller then works in sequence); the feed is stored in *slot
 * before the thread starts, so the work finds it there. The maker announces
 * how many bytes are final with fortimg_feed_put and that no more come with
 * fortimg_feed_close; the user waits for a count with fortimg_feed_wait.
 * fortimg_feed_join waits for the work and frees the feed.
 */
#include <stdlib.h>
#if defined(_WIN32)
#include <windows.h>
#elif !defined(__EMSCRIPTEN__)
#include <pthread.h>
#endif

#if defined(_WIN32) || !defined(__EMSCRIPTEN__)
typedef struct {
    int (*work)(void *);
    void *data;
    long avail;
    int closed;
#if defined(_WIN32)
    HANDLE thread;
    CRITICAL_SECTION lock;
    CONDITION_VARIABLE cond;
#else
    pthread_t thread;
    pthread_mutex_t lock;
    pthread_cond_t cond;
#endif
} feed;

#if defined(_WIN32)
#define LOCK(f) EnterCriticalSection(&(f)->lock)
#define UNLOCK(f) LeaveCriticalSection(&(f)->lock)
#define WAIT(f) SleepConditionVariableCS(&(f)->cond, &(f)->lock, INFINITE)
#define BROADCAST(f) WakeAllConditionVariable(&(f)->cond)
static DWORD WINAPI run(LPVOID p) {
    feed *f = p;
    f->work(f->data);
    return 0;
}
#else
#define LOCK(f) pthread_mutex_lock(&(f)->lock)
#define UNLOCK(f) pthread_mutex_unlock(&(f)->lock)
#define WAIT(f) pthread_cond_wait(&(f)->cond, &(f)->lock)
#define BROADCAST(f) pthread_cond_broadcast(&(f)->cond)
static void *run(void *p) {
    feed *f = p;
    f->work(f->data);
    return NULL;
}
#endif

void *fortimg_feed_start(int (*work)(void *), void *data, void **slot) {
    feed *f = calloc(1, sizeof *f);
    *slot = NULL;
    if (!f) return NULL;
    f->work = work;
    f->data = data;
    *slot = f;
#if defined(_WIN32)
    InitializeCriticalSection(&f->lock);
    InitializeConditionVariable(&f->cond);
    f->thread = CreateThread(NULL, 0, run, f, 0, NULL);
    if (f->thread) return f;
    DeleteCriticalSection(&f->lock);
    *slot = NULL;
#else
    pthread_mutex_init(&f->lock, NULL);
    pthread_cond_init(&f->cond, NULL);
    if (pthread_create(&f->thread, NULL, run, f) == 0) return f;
    pthread_mutex_destroy(&f->lock);
    pthread_cond_destroy(&f->cond);
    *slot = NULL;
#endif
    free(f);
    return NULL;
}

void fortimg_feed_put(void *p, long avail) {
    feed *f = p;
    LOCK(f);
    if (avail > f->avail) f->avail = avail;
    BROADCAST(f);
    UNLOCK(f);
}

void fortimg_feed_close(void *p) {
    feed *f = p;
    LOCK(f);
    f->closed = 1;
    BROADCAST(f);
    UNLOCK(f);
}

long fortimg_feed_wait(void *p, long need) {
    feed *f = p;
    long avail;
    LOCK(f);
    while (f->avail < need && !f->closed) WAIT(f);
    avail = f->avail;
    UNLOCK(f);
    return avail;
}

void fortimg_feed_join(void *p) {
    feed *f = p;
    if (!f) return;
#if defined(_WIN32)
    WaitForSingleObject(f->thread, INFINITE);
    CloseHandle(f->thread);
    DeleteCriticalSection(&f->lock);
#else
    pthread_join(f->thread, NULL);
    pthread_mutex_destroy(&f->lock);
    pthread_cond_destroy(&f->cond);
#endif
    free(f);
}
#else
/* the browser: no threads, so decoding goes in sequence */
void *fortimg_feed_start(int (*work)(void *), void *data, void **slot) {
    (void)work;
    (void)data;
    *slot = NULL;
    return NULL;
}
void fortimg_feed_put(void *p, long avail) {
    (void)p;
    (void)avail;
}
void fortimg_feed_close(void *p) { (void)p; }
long fortimg_feed_wait(void *p, long need) {
    (void)p;
    return need;
}
void fortimg_feed_join(void *p) { (void)p; }
#endif
