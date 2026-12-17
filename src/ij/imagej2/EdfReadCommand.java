package ij.imagej2;

import ij.plugin.EdfRead;
import java.io.File;
import org.scijava.command.Command;
import org.scijava.plugin.Plugin;

@Plugin(type = Command.class, menuPath = "Plugins>MAUD>Readers>Open EDF image")
public class EdfReadCommand extends MaudFileCommand {

  @Override
  protected void open(File input) {
    new EdfRead().run(input.getPath());
  }
}
