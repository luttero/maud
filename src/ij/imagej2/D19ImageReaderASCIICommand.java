package ij.imagej2;

import ij.plugin.D19ImageReaderASCII;
import java.io.File;
import org.scijava.command.Command;
import org.scijava.plugin.Plugin;

@Plugin(type = Command.class, menuPath = "Plugins>MAUD>Readers>Open D19 ASCII image")
public class D19ImageReaderASCIICommand extends MaudFileCommand {

  @Override
  protected void open(File input) {
    new D19ImageReaderASCII().run(input.getPath());
  }
}
