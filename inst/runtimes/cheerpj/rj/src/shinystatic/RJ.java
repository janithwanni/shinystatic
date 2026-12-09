package shinystatic;

import java.lang.reflect.*;
import java.util.*;

/** rJava's calling conventions over CheerpJ's JavaScript interop.
 *
 *  <p>Every call from R goes through {@link #call}: the arguments arrive as one
 *  typed JSON string (so an R integer is an int, a double a double, a .jarray a
 *  real Java array, a reference a handle id), and the result goes back as typed
 *  JSON, with objects kept here under a handle id. Overloads
 *  are picked by reflection with setAccessible, as rJava's own reflection does,
 *  which also reaches package-private members (ghroute's GHRouter constructor).
 *  A failure comes back as text: a Java exception object cannot be turned into a
 *  string from JavaScript. */
public class RJ {
    // Java objects R holds, by id. JavaScript never touches them: CheerpJ turns
    // some Java values into JS ones on the way out (a double[] becomes a typed
    // array, so boolean[] and byte[] could not be told apart), so everything
    // crosses as strings and the objects stay here.
    static final Map<Integer, Object> handles = new HashMap<>();
    static int next = 0;

    /** One call from R. kind: new | static | invoke | field | sfield | set | sset | class |
     *  member | instanceof | reflect | value | putfile | sync | release.
     *  target: a handle id (0 for none). release: handle ids R has let go of,
     *  comma-separated. Returns {"ok":true,"value":<typed>} or
     *  {"ok":false,"error":"<class>: <message>"}; never throws. */
    public static String call(String kind, String cls, int target, String name, String argsJson,
                              boolean keep, String release) {
        try {
            if (release != null && !release.isEmpty()) {
                for (String id : release.split(",")) handles.remove(Integer.valueOf(id.trim()));
            }
            Object t = null;
            if (target != 0) {
                if (!handles.containsKey(target)) throw new IllegalStateException("unknown reference " + target + " (released?)");
                t = handles.get(target);
            }
            Object[] args = decodeArgs(argsJson == null ? "[]" : argsJson);
            Object value;
            switch (kind) {
                case "release": value = null; break;
                case "new": value = construct(load(cls), args); break;
                case "static": value = invoke(load(cls), null, name, args); break;
                case "invoke":
                    if (t == null) throw new NullPointerException("method " + name + " called on a null reference");
                    value = invoke(t.getClass(), t, name, args);
                    break;
                case "field": value = field(t.getClass(), t, name); break;
                case "sfield": value = field(load(cls), null, name); break;
                case "class": value = load(cls); break;
                case "member": value = member(t != null ? t.getClass() : load(cls), name, t == null); break;
                case "set":
                    if (t == null) throw new NullPointerException("field " + name + " set on a null reference");
                    setField(t.getClass(), t, name, args[0]);
                    value = null;
                    break;
                case "sset": setField(load(cls), null, name, args[0]); value = null; break;
                case "instanceof": value = t != null && load(cls).isInstance(t); break;
                case "reflect": value = reflect(t instanceof Class ? (Class<?>) t : t != null ? t.getClass() : load(cls), name); break;
                case "value": value = t; break;
                case "putfile": value = putFile(name, args.length > 0 ? (String) args[0] : null); break;
                case "sync": value = sync(args); break;
                default: throw new IllegalArgumentException("unknown call kind " + kind);
            }
            return "{\"ok\":true,\"value\":" + encode(value, keep) + "}";
        } catch (Throwable e) {
            Throwable c = e instanceof InvocationTargetException && e.getCause() != null ? e.getCause() : e;
            // The exception stays here as a handle, as rJava's .jgetEx() and the
            // condition's $jobj give it to R.
            int id = ++next;
            handles.put(id, c);
            return "{\"ok\":false,\"error\":" + quote(describe(c)) + ",\"ex\":{\"t\":\"obj\",\"c\":"
                + quote(c.getClass().getName()) + ",\"ref\":" + id + "}}";
        }
    }

    static void setField(Class<?> c, Object target, String name, Object v) throws Throwable {
        for (Class<?> k = c; k != null; k = k.getSuperclass()) {
            try {
                Field f = k.getDeclaredField(name);
                f.setAccessible(true);
                f.set(target, convert(f.getType(), v));
                return;
            } catch (NoSuchFieldException e) { /* look further up */ }
        }
        throw new NoSuchFieldException(name + " in " + c.getName());
    }

    /** .jmethods(), .jconstructors(), .jfields(): the public members, as rJava lists them. */
    static String[] reflect(Class<?> c, String what) {
        Object[] m = "methods".equals(what) ? c.getMethods()
                   : "constructors".equals(what) ? c.getConstructors() : c.getFields();
        String[] out = new String[m.length];
        for (int i = 0; i < m.length; i++) out[i] = m[i].toString();
        return out;
    }

    // ---- files shared with R ------------------------------------------------
    //
    // R and Java see different file systems in the page, so the shim copies a file
    // R names into /files/r/<R path> before Java opens it (putfile), and copies
    // back what Java wrote there (sync).

    /** Writes base64 content to path; with no content, makes the folder and
     *  removes a stale file (Java's /files outlives the page). */
    static Object putFile(String path, String b64) throws Throwable {
        java.io.File f = new java.io.File(path);
        if (f.getParentFile() != null) f.getParentFile().mkdirs();
        if (b64 == null) { f.delete(); return null; }
        try (java.io.OutputStream out = new java.io.FileOutputStream(f)) {
            out.write(java.util.Base64.getMimeDecoder().decode(b64));
        }
        return f.length() + "\t" + f.lastModified();
    }

    /** args: "path\tlength\tmtime" as R last saw each file. Returns, flat, the
     *  path, length, mtime and base64 content of each file that changed. */
    static String[] sync(Object[] args) throws Throwable {
        List<String> out = new ArrayList<>();
        for (Object a : args) {
            String[] p = ((String) a).split("\t");
            java.io.File f = new java.io.File(p[0]);
            if (!f.isFile()) continue;
            String len = Long.toString(f.length()), mt = Long.toString(f.lastModified());
            if (p.length > 2 && len.equals(p[1]) && mt.equals(p[2])) continue;
            byte[] data = java.nio.file.Files.readAllBytes(f.toPath());
            out.add(p[0]); out.add(len); out.add(mt); out.add(java.util.Base64.getEncoder().encodeToString(data));
        }
        return out.toArray(new String[0]);
    }

    public static int handleCount() { return handles.size(); }

    /** Copies a file (one JavaScript put into /str, which Java cannot write to) to
     *  where the app's Java code expects it, under /files, which Java can write
     *  (lock files, a store opened for writing). Returns null, or the failure. */
    public static String copyFile(String from, String to) {
        try {
            java.io.File target = new java.io.File(to);
            if (target.getParentFile() != null) target.getParentFile().mkdirs();
            try (java.io.InputStream in = new java.io.FileInputStream(from);
                 java.io.OutputStream out = new java.io.FileOutputStream(target)) {
                byte[] buf = new byte[1 << 20];
                for (int n; (n = in.read(buf)) > 0; ) out.write(buf, 0, n);
            }
            return null;
        } catch (Throwable t) {
            return describe(t);
        }
    }

    static Class<?> load(String cls) throws ClassNotFoundException {
        switch (cls) {
            case "int": return int.class;
            case "double": return double.class;
            case "boolean": return boolean.class;
            case "long": return long.class;
            case "float": return float.class;
            case "short": return short.class;
            case "byte": return byte.class;
            case "char": return char.class;
        }
        if (cls.startsWith("[")) return Class.forName(cls.replace('/', '.'));
        return Class.forName(cls.replace('/', '.'));
    }

    // ---- overloads ---------------------------------------------------------

    static Object construct(Class<?> c, Object[] args) throws Throwable {
        Constructor<?> best = null;
        int bestScore = Integer.MAX_VALUE;
        for (Constructor<?> k : c.getDeclaredConstructors()) {
            int s = score(k.getParameterTypes(), k.isVarArgs(), args);
            if (s >= 0 && s < bestScore) { best = k; bestScore = s; }
        }
        if (best == null) throw new NoSuchMethodException("no constructor of " + c.getName() + " takes " + signature(args));
        best.setAccessible(true);
        return best.newInstance(coerce(best.getParameterTypes(), args));
    }

    static Object invoke(Class<?> c, Object target, String name, Object[] args) throws Throwable {
        Method best = null;
        int bestScore = Integer.MAX_VALUE;
        for (Class<?> k = c; k != null; k = k.getSuperclass()) {
            for (Method m : k.getDeclaredMethods()) {
                int s = scoreOf(m, name, target, args);
                if (s >= 0 && s < bestScore) { best = m; bestScore = s; }
            }
        }
        if (best == null) {
            // interface default methods and public methods of interfaces
            for (Method m : c.getMethods()) {
                int s = scoreOf(m, name, target, args);
                if (s >= 0 && s < bestScore) { best = m; bestScore = s; }
            }
        }
        if (best == null) throw new NoSuchMethodException("no method " + name + signature(args) + " in " + c.getName());
        best = reachable(best);
        try { best.setAccessible(true); } catch (RuntimeException e) { /* module rules on newer JVMs */ }
        return best.invoke(target, coerce(best.getParameterTypes(), args));
    }

    private static int scoreOf(Method m, String name, Object target, Object[] args) {
        if (!m.getName().equals(name)) return -1;
        if (target == null && !Modifier.isStatic(m.getModifiers())) return -1;
        return score(m.getParameterTypes(), false, args);
    }

    /** A public method of a non-public class (Arrays$ArrayList.toArray) is called
     *  through the public interface or superclass that declares it, as Java
     *  code would. */
    static Method reachable(Method m) {
        if (!Modifier.isPublic(m.getModifiers()) || Modifier.isPublic(m.getDeclaringClass().getModifiers())) return m;
        Deque<Class<?>> todo = new ArrayDeque<>();
        todo.add(m.getDeclaringClass());
        while (!todo.isEmpty()) {
            Class<?> k = todo.poll();
            if (k != m.getDeclaringClass() && Modifier.isPublic(k.getModifiers())) {
                try { return k.getMethod(m.getName(), m.getParameterTypes()); } catch (NoSuchMethodException e) { /* not here */ }
            }
            if (k.getSuperclass() != null) todo.add(k.getSuperclass());
            todo.addAll(Arrays.asList(k.getInterfaces()));
        }
        return m;
    }

    /** What x$name means for rJava's `$`: "field" when name is a public field (its
     *  value is returned), "method" when it is a method (a function is returned),
     *  else "none". Public fields first, as rJava's `$` does: PointList has a
     *  private `size` and a public size(), and x$size() is the method. */
    static String member(Class<?> c, String name, boolean statics) {
        for (Field f : c.getFields()) {
            if (f.getName().equals(name) && (!statics || Modifier.isStatic(f.getModifiers()))) return "field";
        }
        for (Class<?> k = c; k != null; k = k.getSuperclass()) {
            for (Method m : k.getDeclaredMethods()) if (m.getName().equals(name)) return "method";
        }
        for (Method m : c.getMethods()) if (m.getName().equals(name)) return "method";
        return "none";
    }

    static Object field(Class<?> c, Object target, String name) throws Throwable {
        for (Class<?> k = c; k != null; k = k.getSuperclass()) {
            try {
                Field f = k.getDeclaredField(name);
                f.setAccessible(true);
                return f.get(target);
            } catch (NoSuchFieldException e) { /* look further up */ }
        }
        throw new NoSuchFieldException(name + " in " + c.getName());
    }

    /** -1 when the arguments do not fit; otherwise lower is a closer match. */
    static int score(Class<?>[] p, boolean varargs, Object[] a) {
        if (p.length != a.length) return -1;
        int total = 0;
        for (int i = 0; i < p.length; i++) {
            int s = fit(p[i], a[i]);
            if (s < 0) return -1;
            total += s;
        }
        return total;
    }

    static int fit(Class<?> p, Object v) {
        if (v == null) return p.isPrimitive() ? -1 : 1;
        Class<?> c = v.getClass();
        if (p.isPrimitive()) {
            if (p == int.class) return c == Integer.class ? 0 : c == Short.class || c == Byte.class ? 2 : integral(v) ? 4 : -1;
            if (p == double.class) return c == Double.class ? 0 : c == Integer.class || c == Float.class || c == Long.class ? 2 : -1;
            if (p == boolean.class) return c == Boolean.class ? 0 : -1;
            if (p == long.class) return c == Long.class ? 0 : c == Integer.class ? 1 : integral(v) ? 4 : -1;
            if (p == float.class) return c == Float.class ? 0 : c == Double.class ? 1 : c == Integer.class ? 3 : -1;
            if (p == short.class) return c == Short.class ? 0 : c == Byte.class ? 2 : c == Integer.class ? 3 : integral(v) ? 5 : -1;
            if (p == byte.class) return c == Byte.class ? 0 : c == Integer.class ? 3 : integral(v) ? 5 : -1;
            if (p == char.class) return c == String.class && ((String) v).length() == 1 ? 1 : c == Character.class ? 0 : -1;
            return -1;
        }
        if (p.isInstance(v)) return p == c ? 0 : p == Object.class ? 3 : 1;
        if (p == Character.class && c == String.class && ((String) v).length() == 1) return 2;
        if (p == Integer.class && integral(v)) return 4;
        if (p == Long.class && (c == Integer.class || integral(v))) return 4;
        if (p == Double.class && c == Integer.class) return 3;
        if (p == Float.class && (c == Double.class || c == Integer.class)) return 3;
        return -1;
    }

    static boolean integral(Object v) {
        if (v instanceof Double) { double d = (Double) v; return d == Math.rint(d) && !Double.isInfinite(d); }
        return false;
    }

    static Object[] coerce(Class<?>[] p, Object[] a) {
        Object[] out = new Object[a.length];
        for (int i = 0; i < a.length; i++) out[i] = convert(p[i], a[i]);
        return out;
    }

    static Object convert(Class<?> p, Object v) {
        if (v == null) return null;
        Number n = v instanceof Number ? (Number) v : null;
        if (n != null) {
            if (p == int.class || p == Integer.class) return n.intValue();
            if (p == long.class || p == Long.class) return n.longValue();
            if (p == double.class || p == Double.class) return n.doubleValue();
            if (p == float.class || p == Float.class) return n.floatValue();
            if (p == short.class || p == Short.class) return n.shortValue();
            if (p == byte.class || p == Byte.class) return n.byteValue();
        }
        if ((p == char.class || p == Character.class) && v instanceof String) return ((String) v).charAt(0);
        return v;
    }

    static String signature(Object[] args) {
        StringBuilder sb = new StringBuilder("(");
        for (int i = 0; i < args.length; i++) {
            if (i > 0) sb.append(", ");
            sb.append(args[i] == null ? "null" : args[i].getClass().getName());
        }
        return sb.append(")").toString();
    }

    // ---- results -----------------------------------------------------------

    /** The value as typed JSON. keep: object results stay handles ({"t":"obj"}),
     *  as rJava's .jcall does for an L...; return signature. */
    static String encode(Object v, boolean keep) {
        if (v == null) return "{\"t\":\"null\"}";
        Class<?> c = v.getClass();
        if (c.isArray()) {
            Class<?> e = c.getComponentType();
            if (e.isPrimitive()) return "{\"t\":\"[" + code(e) + "\",\"v\":" + primitives(v) + "}";
            if (e == String.class) {
                Object[] a = (Object[]) v;
                StringBuilder sb = new StringBuilder("{\"t\":\"[S\",\"v\":[");
                for (int i = 0; i < a.length; i++) sb.append(i > 0 ? "," : "").append(a[i] == null ? "null" : quote((String) a[i]));
                return sb.append("]}").toString();
            }
            int n = Array.getLength(v);
            StringBuilder sb = new StringBuilder("{\"t\":\"objarray\",\"c\":" + quote(e.getName()) + ",\"v\":[");
            for (int i = 0; i < n; i++) sb.append(i > 0 ? "," : "").append(encode(Array.get(v, i), true));
            return sb.append("]}").toString();
        }
        if (!keep) {
            if (v instanceof String) return "{\"t\":\"S\",\"v\":" + quote((String) v) + "}";
            if (v instanceof Boolean) return "{\"t\":\"Z\",\"v\":" + v + "}";
            if (v instanceof Integer || v instanceof Short || v instanceof Byte) return "{\"t\":\"I\",\"v\":" + v + "}";
            if (v instanceof Long) return "{\"t\":\"J\",\"v\":" + v + "}";
            if (v instanceof Double || v instanceof Float) return "{\"t\":\"D\",\"v\":" + number(((Number) v).doubleValue()) + "}";
            if (v instanceof Character) return "{\"t\":\"S\",\"v\":" + quote(v.toString()) + "}";
        }
        int id = ++next;
        handles.put(id, v);
        return "{\"t\":\"obj\",\"c\":" + quote(c.getName()) + ",\"ref\":" + id + "}";
    }

    static char code(Class<?> e) {
        if (e == double.class) return 'D';
        if (e == int.class) return 'I';
        if (e == boolean.class) return 'Z';
        if (e == long.class) return 'J';
        if (e == float.class) return 'F';
        if (e == short.class) return 'T';
        if (e == byte.class) return 'B';
        return 'C';
    }

    static String primitives(Object a) {
        int n = Array.getLength(a);
        StringBuilder sb = new StringBuilder("[");
        boolean chars = a.getClass().getComponentType() == char.class;
        for (int i = 0; i < n; i++) {
            if (i > 0) sb.append(',');
            Object x = Array.get(a, i);
            if (x instanceof Double || x instanceof Float) sb.append(number(((Number) x).doubleValue()));
            else if (chars) sb.append(quote(x.toString()));
            else sb.append(x);
        }
        return sb.append(']').toString();
    }

    static String number(double d) {
        if (Double.isNaN(d)) return "\"NaN\"";
        if (Double.isInfinite(d)) return d > 0 ? "\"Inf\"" : "\"-Inf\"";
        return Double.toString(d);
    }

    static String quote(String s) {
        StringBuilder out = new StringBuilder("\"");
        for (int i = 0; i < s.length(); i++) {
            char c = s.charAt(i);
            if (c == '"' || c == '\\') out.append('\\').append(c);
            else if (c < 0x20) out.append(String.format("\\u%04x", (int) c));
            else out.append(c);
        }
        return out.append('"').toString();
    }

    static String describe(Throwable t) {
        StringBuilder out = new StringBuilder();
        for (Throwable c = t; c != null && out.length() < 2000; c = c.getCause()) {
            if (out.length() > 0) out.append(" <- ");
            out.append(c.getClass().getName());
            if (c.getMessage() != null) out.append(": ").append(c.getMessage());
            if (c.getCause() == c) break;
        }
        return out.toString();
    }

    // ---- arguments -----------------------------------------------------------
    //
    // [{"t":"D","v":1.5}, {"t":"I","v":3}, {"t":"Z","v":true}, {"t":"S","v":"x"},
    //  {"t":"null"}, {"t":"ref","i":0}, {"t":"[D","v":[..]}, {"t":"[I",..},
    //  {"t":"[Z",..}, {"t":"[S",..}, {"t":"[L","c":"com.x.Y","v":[<arg>, ..]}]

    static Object[] decodeArgs(String json) throws Exception {
        Object parsed = new Json(json).value();
        List<?> list = (List<?>) parsed;
        Object[] out = new Object[list.size()];
        for (int i = 0; i < out.length; i++) out[i] = decode((Map<?, ?>) list.get(i));
        return out;
    }

    static Object decode(Map<?, ?> a) throws Exception {
        String t = (String) a.get("t");
        Object v = a.get("v");
        switch (t) {
            case "null": return null;
            case "ref": {
                int id = ((Number) a.get("i")).intValue();
                if (!handles.containsKey(id)) throw new IllegalStateException("unknown reference " + id + " (released?)");
                return handles.get(id);
            }
            case "D": return num(v);
            case "I": return ((Number) v).intValue();
            case "J": return ((Number) v).longValue();
            case "Z": return v;
            case "S": return v;
            case "F": return (float) num(v);
            case "T": return ((Number) v).shortValue();
            case "B": return ((Number) v).byteValue();
            case "C": return v instanceof String ? (Object) ((String) v).charAt(0) : (Object) (char) ((Number) v).intValue();
            case "[T": { List<?> l = (List<?>) v; short[] r = new short[l.size()]; for (int i = 0; i < r.length; i++) r[i] = ((Number) l.get(i)).shortValue(); return r; }
            case "[B": { List<?> l = (List<?>) v; byte[] r = new byte[l.size()]; for (int i = 0; i < r.length; i++) r[i] = ((Number) l.get(i)).byteValue(); return r; }
            case "[C": { List<?> l = (List<?>) v; char[] r = new char[l.size()]; for (int i = 0; i < r.length; i++) { Object x = l.get(i); r[i] = x instanceof String ? ((String) x).charAt(0) : (char) ((Number) x).intValue(); } return r; }
            case "[D": { List<?> l = (List<?>) v; double[] r = new double[l.size()]; for (int i = 0; i < r.length; i++) r[i] = num(l.get(i)); return r; }
            case "[F": { List<?> l = (List<?>) v; float[] r = new float[l.size()]; for (int i = 0; i < r.length; i++) r[i] = (float) num(l.get(i)); return r; }
            case "[I": { List<?> l = (List<?>) v; int[] r = new int[l.size()]; for (int i = 0; i < r.length; i++) r[i] = ((Number) l.get(i)).intValue(); return r; }
            case "[J": { List<?> l = (List<?>) v; long[] r = new long[l.size()]; for (int i = 0; i < r.length; i++) r[i] = ((Number) l.get(i)).longValue(); return r; }
            case "[Z": { List<?> l = (List<?>) v; boolean[] r = new boolean[l.size()]; for (int i = 0; i < r.length; i++) r[i] = (Boolean) l.get(i); return r; }
            case "[S": { List<?> l = (List<?>) v; String[] r = new String[l.size()]; for (int i = 0; i < r.length; i++) r[i] = (String) l.get(i); return r; }
            case "[L": {
                List<?> l = (List<?>) v;
                Object[] r = (Object[]) Array.newInstance(load((String) a.get("c")), l.size());
                for (int i = 0; i < r.length; i++) r[i] = decode((Map<?, ?>) l.get(i));
                return r;
            }
            default: throw new IllegalArgumentException("unknown argument type " + t);
        }
    }

    static double num(Object v) {
        if (v instanceof Number) return ((Number) v).doubleValue();
        if ("NaN".equals(v) || "NA".equals(v)) return Double.NaN;
        if ("Inf".equals(v)) return Double.POSITIVE_INFINITY;
        if ("-Inf".equals(v)) return Double.NEGATIVE_INFINITY;
        throw new IllegalArgumentException("not a number: " + v);
    }

    /** Just enough JSON for the argument format above. */
    static final class Json {
        final String s;
        int i;
        Json(String s) { this.s = s; }

        Object value() {
            ws();
            char c = s.charAt(i);
            if (c == '{') return object();
            if (c == '[') return array();
            if (c == '"') return string();
            if (s.startsWith("true", i)) { i += 4; return Boolean.TRUE; }
            if (s.startsWith("false", i)) { i += 5; return Boolean.FALSE; }
            if (s.startsWith("null", i)) { i += 4; return null; }
            int j = i;
            while (i < s.length() && "+-0123456789.eE".indexOf(s.charAt(i)) >= 0) i++;
            return Double.valueOf(s.substring(j, i));
        }

        Map<String, Object> object() {
            Map<String, Object> m = new HashMap<>();
            i++;
            ws();
            if (s.charAt(i) == '}') { i++; return m; }
            for (;;) {
                ws();
                String k = string();
                ws();
                i++; // ':'
                m.put(k, value());
                ws();
                if (s.charAt(i++) == '}') return m;
            }
        }

        List<Object> array() {
            List<Object> l = new ArrayList<>();
            i++;
            ws();
            if (s.charAt(i) == ']') { i++; return l; }
            for (;;) {
                l.add(value());
                ws();
                if (s.charAt(i++) == ']') return l;
            }
        }

        String string() {
            StringBuilder sb = new StringBuilder();
            i++;
            for (;;) {
                char c = s.charAt(i++);
                if (c == '"') return sb.toString();
                if (c != '\\') { sb.append(c); continue; }
                char e = s.charAt(i++);
                switch (e) {
                    case 'n': sb.append('\n'); break;
                    case 't': sb.append('\t'); break;
                    case 'r': sb.append('\r'); break;
                    case 'b': sb.append('\b'); break;
                    case 'f': sb.append('\f'); break;
                    case 'u': sb.append((char) Integer.parseInt(s.substring(i, i + 4), 16)); i += 4; break;
                    default: sb.append(e);
                }
            }
        }

        void ws() { while (i < s.length() && Character.isWhitespace(s.charAt(i))) i++; }
    }
}
