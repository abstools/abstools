package org.abs_models.backend.java.lib;

import java.lang.ref.Reference;
import java.lang.reflect.Field;
import java.util.Collection;
import java.util.Map;
import java.util.Set;
import org.junit.jupiter.api.Test;
import static org.junit.jupiter.api.Assertions.*;

public class WeakValueHashMapTest {
    // Clearing without enqueueing models the legal interval between the GC
    // clearing a weak referent and publishing its reference on the queue.
    private Reference<?> reference(WeakValueHashMap<String, Object> map, String key)
            throws ReflectiveOperationException {
        Field field = WeakValueHashMap.class.getDeclaredField("map");
        field.setAccessible(true);
        return (Reference<?>) ((Map<?, ?>) field.get(map)).get(key);
    }

    @Test public void immutableSnapshotOmitsClearedButNotEnqueuedValue() throws Exception {
        WeakValueHashMap<String, Object> map = new WeakValueHashMap<>();
        Object live = new Object();
        map.put("live", live);
        map.put("cleared", new Object());
        reference(map, "cleared").clear();
        Map<String, Object> snapshot = Map.copyOf(map);
        assertEquals(1, snapshot.size());
        assertSame(live, snapshot.get("live"));
        assertFalse(snapshot.containsKey("cleared"));
    }

    @Test public void valuesOmitClearedButNotEnqueuedValue() throws Exception {
        WeakValueHashMap<String, Object> map = new WeakValueHashMap<>();
        Object live = new Object();
        map.put("live", live);
        map.put("cleared", new Object());
        reference(map, "cleared").clear();
        Collection<Object> values = map.values();
        assertEquals(1, values.size());
        assertSame(live, values.iterator().next());
    }

    @Test public void snapshotPinsTheValueItRead() throws Exception {
        WeakValueHashMap<String, Object> map = new WeakValueHashMap<>();
        Object live = new Object();
        map.put("live", live);
        Set<Map.Entry<String, Object>> entries = map.entrySet();
        reference(map, "live").clear();
        assertSame(live, entries.iterator().next().getValue());
    }

    @Test public void staleQueuedReferenceCannotRemoveReplacement() throws Exception {
        WeakValueHashMap<String, Object> map = new WeakValueHashMap<>();
        Object previous = new Object();
        Object replacement = new Object();
        map.put("key", previous);
        Reference<?> old = reference(map, "key");
        map.put("key", replacement);
        old.clear();
        assertTrue(old.enqueue());
        assertSame(replacement, map.get("key"));
        assertEquals(1, map.size());
    }

    @Test public void queuedCurrentReferenceIsRemoved() throws Exception {
        WeakValueHashMap<String, Object> map = new WeakValueHashMap<>();
        map.put("key", new Object());
        Reference<?> current = reference(map, "key");
        current.clear();
        assertTrue(current.enqueue());
        assertTrue(map.isEmpty());
    }
    @Test public void explicitNullIsDistinctFromClearedReference() throws Exception {
        WeakValueHashMap<String, Object> map = new WeakValueHashMap<>();
        Object live = new Object();
        map.put("live", live);
        map.put("nullvalue", null);
        map.put("cleared", new Object());
        reference(map, "cleared").clear();
        assertEquals(2, map.values().size());
        assertTrue(map.values().contains(null));
        assertTrue(map.containsValue(null));
        assertTrue(map.entrySet().contains(new java.util.AbstractMap.SimpleImmutableEntry<>("nullvalue", null)));
        assertFalse(map.entrySet().contains(new java.util.AbstractMap.SimpleImmutableEntry<>("cleared", null)));
        assertSame(live, map.get("live"));
    }

    @Test public void staleQueuedReferenceCannotRemoveExplicitNullReplacement() throws Exception {
        WeakValueHashMap<String, Object> map = new WeakValueHashMap<>();
        Object live = new Object();
        map.put("key", live);
        Reference<?> old = reference(map, "key");
        map.put("key", null);
        old.clear();
        assertTrue(old.enqueue());
        assertTrue(map.containsKey("key"));
        assertTrue(map.containsValue(null));
        assertEquals(1, map.values().size());
    }
}
