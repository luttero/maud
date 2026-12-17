package ij.imagej2;

import java.io.BufferedReader;
import java.io.BufferedWriter;
import java.io.IOException;
import java.io.InputStream;
import java.io.InputStreamReader;
import java.io.OutputStreamWriter;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

final class NexusReader {
    private static final String WORKER_SOURCE = "EsrfFrameWorker.java";
    private static final Pattern DATASET_LINE = Pattern.compile(
            "^(/.*?)\\s+(?:(?:External|Soft) Link\\s+.*?\\{)?Dataset\\s+\\{([^{}]+)\\}\\}?(?:\\s.*)?$");
    private static final Pattern FRAME_READY = Pattern.compile(
            "^ESRF_FRAME_READY ([0-9]+) ([1248]) ([123])$");

    static final class Dataset {
        final String path;
        final long frames;
        final long height;
        final long width;

        Dataset(String path, long frames, long height, long width) {
            this.path = path;
            this.frames = frames;
            this.height = height;
            this.width = width;
        }

        @Override
        public String toString() {
            return path + "   (" + frames + " frames, " + width + " × " + height + ")";
        }
    }

    interface FrameHandler {
        void open(Path tiff, int frame, int pixelBytes, int sampleFormat) throws IOException;
    }

    private final String java;
    private final String hdf5;
    private final String h5ls;
    private final String plugins;

    NexusReader(String java, String hdf5, String h5ls, String plugins) {
        this.java = java;
        this.hdf5 = hdf5;
        this.h5ls = h5ls;
        this.plugins = plugins;
    }

    List<Dataset> list(Path input) throws IOException, InterruptedException {
        Map<String, Dataset> datasets = new LinkedHashMap<>();
        run(Arrays.asList(h5ls, "--recursive", "--full", "--follow-symlinks",
                input.toAbsolutePath().toString()), false, line -> {
            Dataset dataset = parseDataset(line);
            if (dataset == null) {
                return false;
            }
            datasets.putIfAbsent(dataset.path, dataset);
            return true;
        });
        return new ArrayList<>(datasets.values());
    }

    static Dataset parseDataset(String line) {
        Matcher match = DATASET_LINE.matcher(line);
        if (!match.matches()) {
            return null;
        }
        String[] parts = match.group(2).split(",");
        if (parts.length != 2 && parts.length != 3) {
            return null;
        }
        long[] shape = new long[parts.length];
        try {
            for (int i = 0; i < parts.length; i++) {
                shape[i] = Long.parseLong(parts[i].split("/", 2)[0].trim());
                if (shape[i] <= 0) {
                    return null;
                }
            }
        } catch (NumberFormatException malformedShape) {
            return null;
        }

        int last = shape.length - 1;
        return new Dataset(match.group(1), parts.length == 3 ? shape[0] : 1,
                shape[last - 1], shape[last]);
    }

    String read(Path input, Dataset dataset, int[] frames, Path outputDir,
                FrameHandler handler) throws IOException, InterruptedException {
        Path scratch = Files.createTempDirectory("esrf-nexus-");
        Path source = scratch.resolve(WORKER_SOURCE);
        Path selections = scratch.resolve("frames.txt");
        Path tiffDir = outputDir == null ? scratch : outputDir.toAbsolutePath();
        try {
            if (outputDir != null) {
                Files.createDirectories(tiffDir);
                for (int frame : frames) {
                    Path target = tiffDir.resolve(fileName(frame));
                    if (Files.exists(target)) {
                        throw new IOException("An output file already exists: " + target);
                    }
                }
            }
            try (InputStream resource = NexusReader.class.getResourceAsStream("/" + WORKER_SOURCE)) {
                if (resource == null) {
                    throw new IOException("The plugin JAR is missing its HDF5 worker.");
                }
                Files.copy(resource, source);
            }
            List<String> numbers = new ArrayList<>(frames.length);
            for (int frame : frames) {
                numbers.add(Integer.toString(frame));
            }
            Files.write(selections, numbers, StandardCharsets.UTF_8);

            int[] processed = {0};
            String diagnostics = run(Arrays.asList(java, "--enable-native-access=ALL-UNNAMED",
                    source.toString(), hdf5, input.toAbsolutePath().toString(), dataset.path,
                    tiffDir.toString(), selections.toString()), true, line -> {
                Matcher match = FRAME_READY.matcher(line);
                if (!match.matches()) {
                    return false;
                }
                int frame = Integer.parseInt(match.group(1));
                if (processed[0] >= frames.length || frames[processed[0]] != frame) {
                    throw new IOException("Unexpected frame from the HDF5 worker: " + frame);
                }
                Path tiff = tiffDir.resolve(fileName(frame));
                handler.open(tiff, frame, Integer.parseInt(match.group(2)),
                        Integer.parseInt(match.group(3)));
                if (outputDir == null) {
                    Files.delete(tiff);
                }
                processed[0]++;
                return true;
            });
            if (processed[0] != frames.length) {
                throw new IOException("Only " + processed[0] + " of " + frames.length
                        + " selected frames were delivered.");
            }
            return diagnostics;
        } finally {
            // The workspace contains only files created by this import.
            try (java.nio.file.DirectoryStream<Path> temporaryFiles = Files.newDirectoryStream(scratch)) {
                for (Path file : temporaryFiles) {
                    Files.deleteIfExists(file);
                }
            }
            Files.deleteIfExists(scratch);
        }
    }

    static String fileName(int frame) {
        return String.format(Locale.ROOT, "frame_%06d.tif", frame);
    }

    private interface LineHandler {
        boolean accept(String line) throws IOException;
    }

    private String run(List<String> command, boolean acknowledge, LineHandler handler)
            throws IOException, InterruptedException {
        ProcessBuilder builder = new ProcessBuilder(command).redirectErrorStream(true);
        if (!plugins.isEmpty()) {
            builder.environment().put("HDF5_PLUGIN_PATH", plugins);
        }
        Process process;
        try {
            process = builder.start();
        } catch (IOException failure) {
            throw new IOException("Cannot start " + command.get(0)
                    + ". Check Plugins > ESRF > NeXus Reader Settings.", failure);
        }

        StringBuilder diagnostics = new StringBuilder();
        try (BufferedReader output = new BufferedReader(new InputStreamReader(
                process.getInputStream(), StandardCharsets.UTF_8));
             BufferedWriter input = new BufferedWriter(new OutputStreamWriter(
                     process.getOutputStream(), StandardCharsets.UTF_8))) {
            String line;
            while ((line = output.readLine()) != null) {
                if (handler.accept(line)) {
                    if (acknowledge) {
                        input.write("NEXT\n");
                        input.flush();
                    }
                } else {
                    diagnostics.append(line).append('\n');
                    if (diagnostics.length() > 16000) {
                        diagnostics.delete(0, diagnostics.length() - 16000);
                    }
                }
            }
            int exit = process.waitFor();
            if (exit != 0) {
                throw new IOException(command.get(0) + " exited with status " + exit + ".\n"
                        + diagnostics);
            }
            return diagnostics.toString();
        } finally {
            if (process.isAlive()) {
                process.destroyForcibly();
                // Wait for the worker to release its files before deleting the workspace.
                try {
                    process.waitFor();
                } catch (InterruptedException stopped) {
                    Thread.currentThread().interrupt();
                }
            }
        }
    }
}
