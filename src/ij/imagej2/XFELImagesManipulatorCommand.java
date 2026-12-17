package ij.imagej2;

import ij.plugin.XFELImagesManipulator;
import java.io.File;
import org.scijava.command.Command;
import org.scijava.plugin.Plugin;

@Plugin(type = Command.class, menuPath = "Plugins>MAUD>Batch>Prepare XFEL images")
public class XFELImagesManipulatorCommand extends MaudFileCommand {

  @Override
  protected void open(File input) {
    new XFELImagesManipulator().run(input.getPath());
  }
}
