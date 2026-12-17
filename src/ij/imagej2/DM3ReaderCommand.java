package ij.imagej2;

import ij.plugin.DM3_Reader;
import java.io.File;
import org.scijava.command.Command;
import org.scijava.plugin.Plugin;

@Plugin(type = Command.class, menuPath = "Plugins>MAUD>Readers>Open Digital Micrograph DM3 image")
public class DM3ReaderCommand extends MaudFileCommand {

  @Override
  protected void open(File input) {
    DM3_Reader reader = new DM3_Reader();
    reader.run(input.getPath());
    if (reader.getProcessor() == null) {
      cancel("Could not read " + input);
    } else {
      reader.show();
    }
  }
}
