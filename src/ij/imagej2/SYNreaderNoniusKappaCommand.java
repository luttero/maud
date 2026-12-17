package ij.imagej2;

import ij.plugin.SYNreaderNoniusKappa;
import java.io.File;
import org.scijava.command.Command;
import org.scijava.plugin.Plugin;

@Plugin(type = Command.class, menuPath = "Plugins>MAUD>Readers>Open Nonius .syn image")
public class SYNreaderNoniusKappaCommand extends MaudFileCommand {

  @Override
  protected void open(File input) {
    new SYNreaderNoniusKappa().run(input.getPath());
  }
}
