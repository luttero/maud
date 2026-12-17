package ij.plugin;

import ij.IJ;
import ij.ImagePlus;
import ij.io.FileInfo;
import ij.io.FileOpener;
import ij.io.FileSaver;
import ij.io.OpenDialog;
import ij.measure.Calibration;

import java.io.File;
import java.io.IOException;

/** Converts the raw odeiger detector files used by MAUD. */
public class FromOdeigerToTiff implements PlugIn {

  @Override
  public void run(String arg) {
    OpenDialog dialog = new OpenDialog("Choose first image file", arg);
    if (dialog.getFileName() == null) return;
    try {
      convert(new File(dialog.getDirectory(), dialog.getFileName()));
    } catch (IOException failure) {
      IJ.error("Convert odeiger images to TIFF", failure.getMessage());
    }
  }

  public void convert(File firstFile) throws IOException {
    File first = firstFile.getAbsoluteFile();
    if (!first.isFile()) {
      throw new IOException("Cannot read detector file " + first);
    }
    String name = first.getName();
    int dot = name.lastIndexOf('.');
    if (dot <= 0) {
      throw new IOException("The detector file must have an extension: " + first);
    }
    String stem = name.substring(0, dot);
    String suffix = name.substring(dot);
    int numberStart = stem.length();
    while (numberStart > 0 && is0to9(stem.charAt(numberStart - 1))) numberStart--;
    if (numberStart == stem.length()) {
      convertFrame(first, stem, -2);
      return;
    }

    String prefix = stem.substring(0, numberStart);
    String digits = stem.substring(numberStart);
    long frame;
    try {
      frame = Long.parseLong(digits);
    } catch (NumberFormatException failure) {
      throw new IOException("Invalid frame number in " + first, failure);
    }
    int padding = digits.charAt(0) == '0' ? digits.length() : 0;
    File current = first;
    while (current.isFile()) {
      String currentName = current.getName();
      convertFrame(current, currentName.substring(0, currentName.length() - suffix.length()), -1);
      if (frame == Long.MAX_VALUE) break;
      String next = Long.toString(++frame);
      StringBuilder padded = new StringBuilder(prefix);
      for (int i = next.length(); i < padding; i++) padded.append('0');
      current = new File(first.getParentFile(), padded.append(next).append(suffix).toString());
    }
  }

  private void convertFrame(File input, String stem, double offset) throws IOException {
    File output = new File(input.getParentFile(), stem + ".tif");
    if (output.getCanonicalFile().equals(input.getCanonicalFile())) {
      throw new IOException("Output would overwrite detector input " + input);
    }
    FileInfo raw = new FileInfo();
    raw.fileFormat = FileInfo.RAW;
    raw.fileType = FileInfo.GRAY32_INT;
    raw.fileName = input.getName();
    raw.directory = input.getParent() + File.separator;
    raw.width = 1030;
    raw.height = 1065;
    raw.offset = 5120;
    raw.nImages = 1;
    raw.intelByteOrder = true;
    raw.whiteIsZero = true;

    ImagePlus image = new FileOpener(raw).open(false);
    if (image == null) throw new IOException("Cannot open detector file " + input);
    try {
      Calibration cal = image.getCalibration();
      cal.setUnit("mm");
      cal.pixelWidth = cal.pixelHeight = cal.pixelDepth = 0.075;
      image.getProcessor().add(offset);
      if (!new FileSaver(image).saveAsTiff(output.getPath())) {
        throw new IOException("Cannot save " + output);
      }
    } finally {
      image.close();
    }
  }

  public static boolean is0to9(char value) {
    return value >= '0' && value <= '9';
  }
}
