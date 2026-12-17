package ij.imagej2;

import java.io.BufferedReader;
import java.io.IOException;
import java.io.InputStreamReader;
import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.nio.channels.FileChannel;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.util.Arrays;
import java.util.HashMap;
import java.util.Locale;
import java.util.Map;

import static java.lang.foreign.ValueLayout.ADDRESS;
import static java.lang.foreign.ValueLayout.JAVA_INT;
import static java.lang.foreign.ValueLayout.JAVA_LONG;

// Native worker adapted from the standalone ESRF TIFF exporter.
public final class EsrfFrameWorker {
    private static final long DEFAULT = 0L;  // H5P_DEFAULT and H5S_ALL
    private static final int H5S_SELECT_SET = 0;
    private static final int H5T_INTEGER = 0;
    private static final int H5T_FLOAT = 1;
    private static final int H5T_SGN_NONE = 0;
    private static final int H5D_VIRTUAL = 3;

    public static void main(String[] args) throws IOException {
        if (args.length != 5) {
            throw new IllegalArgumentException("Expected HDF5 library, input, dataset, output and frame list.");
        }
        long[] selected = Files.readAllLines(Path.of(args[4])).stream()
                .mapToLong(Long::parseLong).toArray();
        export(Path.of(args[0]), Path.of(args[1]), args[2], Path.of(args[3]), selected);
    }

    private static void export(Path library, Path input, String datasetPath, Path outputDir,
                               long[] selected) throws IOException {
        if (!datasetPath.startsWith("/")) {
            throw new IllegalArgumentException("An absolute HDF5 dataset path is required.");
        }
        try (Arena arena = Arena.ofConfined()) {
            Hdf5 h5 = new Hdf5(library.toRealPath());
            h5.status("H5open");
            try (H5Id file = h5.open("H5Fopen", "H5Fclose",
                         cString(arena, input.toAbsolutePath().toString()), 0, DEFAULT);
                 H5Id data = h5.open("H5Dopen2", "H5Dclose",
                         file.value(), cString(arena, datasetPath), DEFAULT);
                 H5Id space = h5.open("H5Dget_space", "H5Sclose", data.value());
                 H5Id type = h5.open("H5Dget_type", "H5Tclose", data.value());
                 H5Id properties = h5.open("H5Dget_create_plist", "H5Pclose", data.value())) {
                int rank = h5.status("H5Sget_simple_extent_ndims", space.value());
                if (rank != 2 && rank != 3) {
                    throw new IOException("Expected [y,x] or [frame,y,x], got rank " + rank);
                }
                MemorySegment dimensions = arena.allocate(rank * Long.BYTES, Long.BYTES);
                h5.status("H5Sget_simple_extent_dims", space.value(), dimensions,
                        MemorySegment.NULL);
                long[] shape = dimensions.toArray(JAVA_LONG);
                long totalFrames = rank == 3 ? shape[0] : 1;
                if (selected.length == 0) {
                    throw new IllegalArgumentException("Select at least one frame.");
                }
                long previous = -1;
                for (long frame : selected) {
                    if (frame <= previous || frame >= totalFrames) {
                        throw new IllegalArgumentException("Invalid or unsorted frame " + frame
                                + " for dataset " + Arrays.toString(shape));
                    }
                    previous = frame;
                }
                int height = Math.toIntExact(shape[rank - 2]);
                int width = Math.toIntExact(shape[rank - 1]);
                PixelType pixelType = pixelType(h5, type.value());
                long frameBytes = (long) width * height;
                if (width <= 0 || height <= 0
                        || frameBytes > Integer.MAX_VALUE / pixelType.bytes()) {
                    throw new IOException("Frame must be nonempty and smaller than 2 GiB.");
                }
                frameBytes *= pixelType.bytes();
                if (h5.status("H5Pget_layout", properties.value()) == H5D_VIRTUAL) {
                    System.err.println("Virtual dataset: confirm that every source file is "
                            + "present. HDF5 may substitute fill values for missing sources.");
                }
                long memoryType = h5.globalId(pixelType.hdf5Type());
                MemorySegment pixels = arena.allocate(frameBytes, Long.BYTES);
                MemorySegment offset = shapeVector(arena, 0, 0, 0);
                MemorySegment selection = shapeVector(arena, 1, height, width);
                Files.createDirectories(outputDir);

                // A 2-D memory dataspace also accepts a 3-D slab with one frame.
                try (H5Id memorySpace = h5.open("H5Screate_simple", "H5Sclose",
                        2, shapeVector(arena, height, width), MemorySegment.NULL)) {
                    BufferedReader acknowledgments = new BufferedReader(
                            new InputStreamReader(System.in, StandardCharsets.UTF_8));
                    for (long frame : selected) {
                        long fileSpace = DEFAULT;
                        if (rank == 3) {
                            offset.set(JAVA_LONG, 0, frame);
                            h5.status("H5Sselect_hyperslab", space.value(), H5S_SELECT_SET,
                                    offset, MemorySegment.NULL, selection, MemorySegment.NULL);
                            fileSpace = space.value();
                        }
                        h5.status("H5Dread", data.value(), memoryType, memorySpace.value(),
                                fileSpace, DEFAULT, pixels);
                        String name = String.format(Locale.ROOT, "frame_%06d.tif", frame);
                        writeTiff(outputDir.resolve(name), width, height, pixelType,
                                pixels.asByteBuffer());
                        System.out.println("ESRF_FRAME_READY " + frame + " "
                                + pixelType.bytes() + " " + pixelType.sampleFormat());
                        System.out.flush();
                        if (!"NEXT".equals(acknowledgments.readLine())) {
                            throw new IOException("ImageJ stopped the frame import.");
                        }
                    }
                }
            }
        }
    }

    private record PixelType(int bytes, int sampleFormat, String hdf5Type) {}

    private static PixelType pixelType(Hdf5 h5, long type) throws IOException {
        int kind = h5.status("H5Tget_class", type);
        long bytes = h5.number("H5Tget_size", type);
        if (kind == H5T_INTEGER && (bytes == 1 || bytes == 2 || bytes == 4)) {
            boolean unsigned = h5.status("H5Tget_sign", type) == H5T_SGN_NONE;
            return new PixelType((int) bytes, unsigned ? 1 : 2,
                    "H5T_STD_" + (unsigned ? "U" : "I") + (bytes * 8) + "LE_g");
        }
        if (kind == H5T_FLOAT && (bytes == 4 || bytes == 8)) {
            return new PixelType((int) bytes, 3, "H5T_IEEE_F" + (bytes * 8) + "LE_g");
        }
        throw new IOException("Supported pixels are signed/unsigned 8-, 16-, or 32-bit "
                + "integers and 32- or 64-bit floats. HDF5 class=" + kind + ", bytes=" + bytes);
    }

    private static void writeTiff(Path output, int width, int height, PixelType type,
                                  ByteBuffer pixels) throws IOException {
        // Classic little-endian TIFF. The IFD and its inline fields precede one raw strip.
        final int entries = 10;
        final int pixelOffset = 8 + 2 + entries * 12 + 4;
        ByteBuffer header = ByteBuffer.allocate(pixelOffset).order(ByteOrder.LITTLE_ENDIAN);
        header.putShort((short) 0x4949).putShort((short) 42).putInt(8);
        header.putShort((short) entries);
        tiffField(header, 256, 4, width);              // ImageWidth, LONG
        tiffField(header, 257, 4, height);             // ImageLength
        tiffField(header, 258, 3, type.bytes() * 8);   // BitsPerSample, SHORT
        tiffField(header, 259, 3, 1);                 // Compression: none
        tiffField(header, 262, 3, 1);                 // PhotometricInterpretation: BlackIsZero
        tiffField(header, 273, 4, pixelOffset);       // StripOffsets
        tiffField(header, 277, 3, 1);                 // SamplesPerPixel
        tiffField(header, 278, 4, height);             // RowsPerStrip
        tiffField(header, 279, 4, pixels.remaining()); // StripByteCounts
        tiffField(header, 339, 3, type.sampleFormat()); // SampleFormat
        header.putInt(0);                             // No next IFD
        header.flip();

        // Write the complete image before publishing its filename.
        Path temporary = Files.createTempFile(output.getParent(), ".frame-", ".tmp");
        try {
            try (FileChannel out = FileChannel.open(temporary, StandardOpenOption.WRITE)) {
                while (header.hasRemaining()) {
                    out.write(header);
                }
                while (pixels.hasRemaining()) {
                    out.write(pixels);
                }
            }
            Files.move(temporary, output);
        } finally {
            Files.deleteIfExists(temporary);
        }
    }

    private static void tiffField(ByteBuffer header, int tag, int fieldType, int value) {
        header.putShort((short) tag).putShort((short) fieldType).putInt(1).putInt(value);
    }

    private static MemorySegment cString(Arena arena, String value) {
        if (value.indexOf(0) >= 0) {
            throw new IllegalArgumentException("A path contains a NUL character.");
        }
        byte[] bytes = value.getBytes(StandardCharsets.UTF_8);
        MemorySegment string = arena.allocate(bytes.length + 1L, 1);
        string.asByteBuffer().put(bytes).put((byte) 0);
        return string;
    }

    private static MemorySegment shapeVector(Arena arena, long... values) {
        MemorySegment array = arena.allocate((long) values.length * Long.BYTES, Long.BYTES);
        for (int i = 0; i < values.length; i++) {
            array.setAtIndex(JAVA_LONG, i, values[i]);
        }
        return array;
    }

    private record H5Id(Hdf5 h5, long value, String closeFunction) implements AutoCloseable {
        @Override
        public void close() throws IOException {
            h5.status(closeFunction, value);
        }
    }

    private static final class Hdf5 {
        private static final Map<Path, SymbolLookup> LIBRARIES = new HashMap<>();

        private final SymbolLookup symbols;
        private final Linker linker = Linker.nativeLinker();
        private final Map<String, MethodHandle> methods = new HashMap<>();

        Hdf5(Path library) {
            // HDF5 can register process-exit callbacks. Keep its code loaded for the JVM lifetime.
            symbols = LIBRARIES.computeIfAbsent(library,
                    path -> SymbolLookup.libraryLookup(path, Arena.global()));
        }

        H5Id open(String function, String closeFunction, Object... arguments) throws IOException {
            long id = number(function, arguments);
            if (id < 0) {
                throw new IOException(function + " failed. See the HDF5 diagnostic above.");
            }
            return new H5Id(this, id, closeFunction);
        }

        int status(String function, Object... arguments) throws IOException {
            int value = (int) call(function, JAVA_INT, arguments);
            if (value < 0) {
                throw new IOException(function + " failed. See the HDF5 diagnostic above.");
            }
            return value;
        }

        long number(String function, Object... arguments) throws IOException {
            return (long) call(function, JAVA_LONG, arguments);
        }

        long globalId(String name) throws IOException {
            MemorySegment symbol = symbols.find(name)
                    .orElseThrow(() -> new IOException("Missing HDF5 symbol " + name));
            return symbol.reinterpret(Long.BYTES).get(JAVA_LONG, 0);
        }

        private Object call(String function, ValueLayout result, Object... arguments)
                throws IOException {
            MethodHandle method = methods.get(function);
            if (method == null) {
                ValueLayout[] parameters = new ValueLayout[arguments.length];
                for (int i = 0; i < arguments.length; i++) {
                    if (arguments[i] instanceof MemorySegment) {
                        parameters[i] = ADDRESS;
                    } else if (arguments[i] instanceof Long) {
                        parameters[i] = JAVA_LONG;
                    } else if (arguments[i] instanceof Integer) {
                        parameters[i] = JAVA_INT;
                    } else {
                        throw new IllegalArgumentException("Unsupported native argument type");
                    }
                }
                MemorySegment symbol = symbols.find(function)
                        .orElseThrow(() -> new IOException("Missing HDF5 symbol " + function));
                method = linker.downcallHandle(symbol, FunctionDescriptor.of(result, parameters));
                methods.put(function, method);
            }
            try {
                return method.invokeWithArguments(arguments);
            } catch (RuntimeException | Error failure) {
                throw failure;
            } catch (Throwable failure) {
                throw new IOException("Native call failed: " + function, failure);
            }
        }
    }
}
