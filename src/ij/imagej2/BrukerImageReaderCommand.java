package ij.imagej2;

import ij.plugin.BrukerImageReader;
import java.io.File;
import org.scijava.command.Command;
import org.scijava.plugin.Plugin;

@Plugin(type = Command.class, menuPath = "Plugins>MAUD>Readers>Open Bruker image")
public class BrukerImageReaderCommand extends MaudFileCommand {

  @Override
  protected void open(File input) {
    new BrukerImageReader().run(input.getPath());
  }
}
