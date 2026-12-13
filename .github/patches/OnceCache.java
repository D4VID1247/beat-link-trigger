package org.deepsymmetry.beatlink.data;

import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.concurrent.Callable;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.FutureTask;

/**
 * XDJ-AZ Link patch: every piece of track data (metadata, beat grid, waveforms, analysis tags) is asked of the
 * player at most once per track, however many track-change updates arrive. Requests made while one is already
 * under way for the same data wait for its answer instead of sending another. A missing answer or an error is
 * remembered for a minute before it may be asked again. The XDJ-AZ reads all of this from its USB stick while
 * it plays; repeated requests (up to thirty a second were seen) made it stall.
 */
final class OnceCache {
    private static final Logger logger = LoggerFactory.getLogger(OnceCache.class);
    private static final long KEEP_FOUND_MS = 60L * 60L * 1000L;
    private static final long KEEP_MISSING_MS = 60L * 1000L;

    private static final class Entry {
        final FutureTask<Object> task;
        volatile long done;
        Entry(FutureTask<Object> task) { this.task = task; }
    }

    private static final ConcurrentHashMap<String, Entry> entries = new ConcurrentHashMap<>();

    private OnceCache() {}

    @SuppressWarnings("unchecked")
    static <T> T fetch(String key, Callable<T> loader) {
        Entry entry = entries.get(key);
        if (entry != null && entry.done > 0) {
            Object value = null;
            try { value = entry.task.get(); } catch (Exception e) { /* remembered failure */ }
            final long age = System.currentTimeMillis() - entry.done;
            if (age < (value != null ? KEEP_FOUND_MS : KEEP_MISSING_MS)) return (T) value;
            entries.remove(key, entry);
            entry = null;
        }
        if (entry == null) {
            final Entry fresh = new Entry(new FutureTask<>(() -> loader.call()));
            final Entry previous = entries.putIfAbsent(key, fresh);
            if (previous == null) {
                fresh.task.run();
                fresh.done = System.currentTimeMillis();
                if (entries.size() > 2000) entries.clear();
                entry = fresh;
            } else {
                entry = previous;
            }
        }
        try {
            return (T) entry.task.get();
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            return null;
        } catch (ExecutionException e) {
            logger.warn("Problem obtaining {}", key, e.getCause());
            return null;
        }
    }

    static void clear() {
        entries.clear();
    }
}
