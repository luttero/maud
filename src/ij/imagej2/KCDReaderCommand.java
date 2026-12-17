package ij.imagej2;

import ij.plugin.KCDReader;
import java.io.File;
import org.scijava.command.Command;
import org.scijava.plugin.Plugin;

@Plugin(type = Command.class, menuPath = "Plugins>MAUD>Readers>Open KappaCCD image")
public class KCDReaderCommand extends MaudFileCommand {

  @Override
  protected void open(File input) {
    new KCDReader().run(input.getPath());
  }
}
