package ij.imagej2;

import java.io.File;
import org.scijava.command.ContextCommand;
import org.scijava.plugin.Parameter;
import org.scijava.widget.FileWidget;

/** Common ImageJ2 input for the existing detector readers. */
abstract class MaudFileCommand extends ContextCommand {

  @Parameter(label = "Detector file", style = FileWidget.OPEN_STYLE, persist = false)
  private File inputFile;

  @Override
  public final void run() {
    if (inputFile == null || !inputFile.isFile()) {
      cancel("Choose an existing detector file.");
      return;
    }
    open(inputFile.getAbsoluteFile());
  }

  protected abstract void open(File input);
}
