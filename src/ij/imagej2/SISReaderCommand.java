package ij.imagej2;

import ij.plugin.SISReader;
import java.io.File;
import org.scijava.command.Command;
import org.scijava.plugin.Plugin;

@Plugin(type = Command.class, menuPath = "Plugins>MAUD>Readers>Open SIS image")
public class SISReaderCommand extends MaudFileCommand {

  @Override
  protected void open(File input) {
    new SISReader().run(input.getPath());
  }
}
