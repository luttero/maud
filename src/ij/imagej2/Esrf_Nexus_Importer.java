package ij.imagej2;

import ij.IJ;
import ij.ImagePlus;
import ij.Prefs;
import ij.WindowManager;

import javax.swing.AbstractListModel;
import javax.swing.BorderFactory;
import javax.swing.JButton;
import javax.swing.JFileChooser;
import javax.swing.JLabel;
import javax.swing.JList;
import javax.swing.JOptionPane;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.JSplitPane;
import javax.swing.JTextField;
import javax.swing.ListSelectionModel;
import javax.swing.SwingUtilities;
import javax.swing.filechooser.FileNameExtensionFilter;

import java.awt.BorderLayout;
import java.awt.Dimension;
import java.awt.GridLayout;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.List;
import java.util.concurrent.Callable;
import java.util.concurrent.FutureTask;

final class Esrf_Nexus_Importer {
    private static final String TITLE = "ESRF NeXus Importer";
    private static final String PREF = "esrf.nexus.";

    void open(Path input) {
        run(false, input);
    }

    void configure() {
        run(true, null);
    }

    private void run(boolean configure, Path input) {
        if (SwingUtilities.isEventDispatchThread()) {
            new Thread(() -> run(configure, input), "ESRF NeXus import").start();
            return;
        }

        try {
            if (configure) {
                onUi(Esrf_Nexus_Importer::editSettings);
            } else {
                importFrames(input);
            }
        } catch (InterruptedException stopped) {
            Thread.currentThread().interrupt();
        } catch (IOException failure) {
            IJ.log(TITLE + "\n" + failure.getMessage());
            String message = failure.getMessage();
            int firstLine = message.indexOf('\n');
            if (firstLine >= 0) {
                message = message.substring(0, firstLine) + "\nSee the ImageJ Log for details.";
            }
            IJ.error(TITLE, message);
        } catch (Exception failure) {
            IJ.handleException(failure);
        } finally {
            IJ.showProgress(1.0);
            IJ.showStatus("");
        }
    }

    private static void importFrames(Path input) throws Exception {
        NexusReader reader = Prefs.get(PREF + "configured", false)
                ? settings() : onUi(Esrf_Nexus_Importer::editSettings);
        if (reader == null) {
            return;
        }
        IJ.showStatus("Listing detector datasets...");
        List<NexusReader.Dataset> datasets = reader.list(input);
        if (datasets.isEmpty()) {
            IJ.error(TITLE, "No nonempty 2-D images or 3-D frame stacks were found.");
            return;
        }

        Selection selection = onUi(() -> selectFrames(datasets));
        if (selection == null) {
            return;
        }

        String macro = selection.macro == null ? null
                : new String(Files.readAllBytes(selection.macro), StandardCharsets.UTF_8);
        int width = Math.toIntExact(selection.dataset.width);
        int height = Math.toIntExact(selection.dataset.height);
        int[] opened = {0};
        boolean[] precisionNotice = {false};
        String diagnostics = reader.read(input, selection.dataset, selection.frames, selection.output,
                (tiff, frame, bytes, format) -> {
                    IJ.showStatus("Opening ESRF frame " + frame + "...");
                    if (!precisionNotice[0] && (bytes == 8 || (bytes == 4 && format != 3))) {
                        IJ.showMessage(TITLE,
                                "ImageJ displays this dataset as 32-bit floating point.\n"
                                + "Large 32-bit integer counts or 64-bit floats may be rounded.\n"
                                + "TIFFs kept by the importer retain the original pixel values.");
                        precisionNotice[0] = true;
                    }

                    String name = input.getFileName() + " • " + selection.dataset.path
                            + " • " + NexusReader.fileName(frame);
                    ImagePlus image = new ImagePlus(name,
                            FramePixels.open(tiff, width, height, bytes, format));
                    image.setProperty("ESRF file", input.toAbsolutePath().toString());
                    image.setProperty("ESRF dataset", selection.dataset.path);
                    image.setProperty("ESRF frame", Integer.toString(frame));
                    image.show();
                    if (macro != null) {
                        WindowManager.setCurrentWindow(image.getWindow());
                        if ("[aborted]".equals(IJ.runMacro(macro, Integer.toString(frame)))) {
                            throw new IOException("The macro stopped on frame " + frame
                                    + ". Earlier frames may have been processed.");
                        }
                    }
                    IJ.showProgress(++opened[0], selection.frames.length);
                });
        if (!diagnostics.trim().isEmpty()) {
            IJ.log(TITLE + "\n" + diagnostics.trim());
        }
    }

    private static Selection selectFrames(List<NexusReader.Dataset> datasets) {
        JList<NexusReader.Dataset> datasetList = new JList<>(
                datasets.toArray(new NexusReader.Dataset[0]));
        datasetList.setSelectionMode(ListSelectionModel.SINGLE_SELECTION);
        JList<String> frames = new JList<>();
        frames.setPrototypeCellValue("frame_0000000000.tif");
        frames.setSelectionMode(ListSelectionModel.MULTIPLE_INTERVAL_SELECTION);

        datasetList.addListSelectionListener(event -> {
            if (event.getValueIsAdjusting()) {
                return;
            }
            NexusReader.Dataset selected = datasetList.getSelectedValue();
            int count = selected == null || selected.frames > Integer.MAX_VALUE
                    ? 0 : (int) selected.frames;
            frames.setModel(new AbstractListModel<String>() {
                @Override public int getSize() { return count; }
                @Override public String getElementAt(int index) {
                    return NexusReader.fileName(index);
                }
            });
            if (count > 0) {
                frames.setSelectedIndex(0);
            }
        });
        datasetList.setSelectedIndex(0);

        JScrollPane datasetPane = new JScrollPane(datasetList);
        datasetPane.setBorder(BorderFactory.createTitledBorder("Detector dataset"));
        JScrollPane framesPane = new JScrollPane(frames);
        framesPane.setBorder(BorderFactory.createTitledBorder("TIFF frames (zero-based)"));
        JButton all = new JButton("Select all frames");
        all.addActionListener(event -> {
            int size = frames.getModel().getSize();
            if (size > 0) {
                frames.setSelectionInterval(0, size - 1);
            }
        });
        JPanel framePanel = new JPanel(new BorderLayout());
        framePanel.add(framesPane, BorderLayout.CENTER);
        framePanel.add(all, BorderLayout.SOUTH);

        JSplitPane lists = new JSplitPane(JSplitPane.HORIZONTAL_SPLIT, datasetPane, framePanel);
        lists.setResizeWeight(0.65);
        lists.setDividerLocation(475);
        lists.setPreferredSize(new Dimension(760, 330));

        JTextField macroField = new JTextField();
        JTextField outputField = new JTextField();
        JPanel options = new JPanel(new GridLayout(0, 1, 0, 4));
        options.add(pathRow("ImageJ macro (optional)", macroField,
                "Choose a saved ImageJ macro", new FileNameExtensionFilter("ImageJ macro", "ijm", "txt"),
                false));
        options.add(pathRow("Keep original TIFFs in (optional)", outputField,
                "Choose where to keep TIFFs", null, true));
        JPanel panel = new JPanel(new BorderLayout(0, 8));
        panel.add(lists, BorderLayout.CENTER);
        panel.add(options, BorderLayout.SOUTH);

        while (JOptionPane.showConfirmDialog(IJ.getInstance(), panel, "Open ESRF detector frames",
                JOptionPane.OK_CANCEL_OPTION, JOptionPane.PLAIN_MESSAGE) == JOptionPane.OK_OPTION) {
            NexusReader.Dataset dataset = datasetList.getSelectedValue();
            int[] selected = frames.getSelectedIndices();
            if (dataset == null || selected.length == 0) {
                IJ.error(TITLE, "Select a dataset and one or more TIFF frames.");
                continue;
            }

            try {
                Path macro = optionalPath(macroField);
                Path output = optionalPath(outputField);
                if (macro != null && !Files.isRegularFile(macro)) {
                    IJ.error(TITLE, "Choose an existing ImageJ macro file.");
                    continue;
                }
                return new Selection(dataset, selected, macro, output);
            } catch (IllegalArgumentException invalidPath) {
                IJ.error(TITLE, invalidPath.getMessage());
            }
        }
        return null;
    }

    private static final class Selection {
        final NexusReader.Dataset dataset;
        final int[] frames;
        final Path macro;
        final Path output;

        Selection(NexusReader.Dataset dataset, int[] frames, Path macro, Path output) {
            this.dataset = dataset;
            this.frames = frames;
            this.macro = macro;
            this.output = output;
        }
    }

    private static NexusReader settings() {
        return new NexusReader(Prefs.get(PREF + "java", defaultJava()),
                Prefs.get(PREF + "hdf5", defaultHdf5()),
                Prefs.get(PREF + "h5ls", defaultH5ls()),
                Prefs.get(PREF + "filters", inheritedFilters()));
    }

    private static NexusReader editSettings() {
        JTextField java = new JTextField(Prefs.get(PREF + "java", defaultJava()), 43);
        JTextField hdf5 = new JTextField(Prefs.get(PREF + "hdf5", defaultHdf5()), 43);
        JTextField h5ls = new JTextField(Prefs.get(PREF + "h5ls", defaultH5ls()), 43);
        JTextField filters = new JTextField(Prefs.get(PREF + "filters", inheritedFilters()), 43);

        JPanel panel = new JPanel(new GridLayout(0, 1, 0, 4));
        panel.add(pathRow("Java executable (JDK 22 or newer)", java, "Choose the Java executable",
                null, false));
        panel.add(pathRow("Native HDF5 library", hdf5, "Choose libhdf5", null, false));
        panel.add(pathRow("h5ls executable", h5ls, "Choose h5ls", null, false));
        panel.add(pathRow("HDF5 filter directory (Bitshuffle)", filters,
                "Choose the HDF5 filter directory", null, true));
        panel.add(new JLabel("Leaving the filter directory blank uses Fiji's inherited environment."));

        while (JOptionPane.showConfirmDialog(IJ.getInstance(), panel, "ESRF NeXus reader settings",
                JOptionPane.OK_CANCEL_OPTION, JOptionPane.PLAIN_MESSAGE) == JOptionPane.OK_OPTION) {
            String javaPath = java.getText().trim();
            String libraryPath = hdf5.getText().trim();
            String listPath = h5ls.getText().trim();
            String filterPath = filters.getText().trim();
            if (javaPath.isEmpty() || libraryPath.isEmpty() || listPath.isEmpty()) {
                IJ.error(TITLE, "Enter Java, the native HDF5 library and h5ls.");
                continue;
            }
            Prefs.set(PREF + "java", javaPath);
            Prefs.set(PREF + "hdf5", libraryPath);
            Prefs.set(PREF + "h5ls", listPath);
            Prefs.set(PREF + "filters", filterPath);
            Prefs.set(PREF + "configured", true);
            return new NexusReader(javaPath, libraryPath, listPath, filterPath);
        }
        return null;
    }

    private static String defaultJava() {
        String version = System.getProperty("java.specification.version", "");
        if (!version.startsWith("1.") && !version.isEmpty() && Integer.parseInt(version) >= 22) {
            return Paths.get(System.getProperty("java.home"), "bin", "java").toString();
        }
        String javaHome = System.getenv("JAVA_HOME");
        if (javaHome != null && !javaHome.isEmpty()) {
            return Paths.get(javaHome, "bin", "java").toString();
        }
        return firstExisting("java", "/opt/homebrew/opt/openjdk@25/bin/java",
                "/usr/local/opt/openjdk@25/bin/java", "/usr/bin/java");
    }

    private static String defaultHdf5() {
        return firstExisting("", "/opt/homebrew/opt/hdf5/lib/libhdf5.dylib",
                "/usr/local/opt/hdf5/lib/libhdf5.dylib");
    }

    private static String defaultH5ls() {
        return firstExisting("h5ls", "/opt/homebrew/opt/hdf5/bin/h5ls",
                "/usr/local/opt/hdf5/bin/h5ls");
    }

    private static String inheritedFilters() {
        String path = System.getenv("HDF5_PLUGIN_PATH");
        return path == null ? "" : path;
    }

    private static String firstExisting(String fallback, String... paths) {
        for (String path : paths) {
            if (Files.isRegularFile(Paths.get(path))) {
                return path;
            }
        }
        return fallback;
    }

    private static Path optionalPath(JTextField field) {
        String text = field.getText().trim();
        return text.isEmpty() ? null : Paths.get(text).toAbsolutePath();
    }

    private static JPanel pathRow(String label, JTextField field, String title,
                                  FileNameExtensionFilter filter, boolean directory) {
        JPanel row = new JPanel(new BorderLayout(6, 2));
        row.add(new JLabel(label), BorderLayout.NORTH);
        row.add(field, BorderLayout.CENTER);
        JButton browse = new JButton("Browse...");
        browse.addActionListener(event -> {
            JFileChooser chooser = chooser(title, filter);
            if (directory) {
                chooser.setFileSelectionMode(JFileChooser.DIRECTORIES_ONLY);
            }
            if (chooser.showOpenDialog(row) == JFileChooser.APPROVE_OPTION) {
                field.setText(chooser.getSelectedFile().getAbsolutePath());
            }
        });
        row.add(browse, BorderLayout.EAST);
        return row;
    }

    private static JFileChooser chooser(String title, FileNameExtensionFilter filter) {
        JFileChooser chooser = new JFileChooser();
        chooser.setDialogTitle(title);
        if (filter != null) {
            chooser.setFileFilter(filter);
        }
        return chooser;
    }

    private static <T> T onUi(Callable<T> dialog) throws Exception {
        if (SwingUtilities.isEventDispatchThread()) {
            return dialog.call();
        }
        FutureTask<T> task = new FutureTask<>(dialog);
        SwingUtilities.invokeAndWait(task);
        return task.get();
    }
}
