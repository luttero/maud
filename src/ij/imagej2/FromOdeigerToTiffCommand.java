package ij.imagej2;

import ij.plugin.FromOdeigerToTiff;
import java.io.File;
import java.io.IOException;
import org.scijava.command.Command;
import org.scijava.plugin.Plugin;

@Plugin(type = Command.class, menuPath = "Plugins>MAUD>Batch>Convert odeiger images to TIFF")
public class FromOdeigerToTiffCommand extends MaudFileCommand {

  @Override
  protected void open(File input) {
    try {
      new FromOdeigerToTiff().convert(input);
    } catch (IOException failure) {
      cancel(failure.getMessage());
    }
  }
}
