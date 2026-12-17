package ij.imagej2;

import ij.plugin.D19ImageReader;
import java.io.File;
import org.scijava.command.Command;
import org.scijava.plugin.Plugin;

@Plugin(type = Command.class, menuPath = "Plugins>MAUD>Readers>Open D19 image (_LAMP)")
public class D19ImageReaderCommand extends MaudFileCommand {

  @Override
  protected void open(File input) {
    new D19ImageReader().run(input.getPath());
  }
}
