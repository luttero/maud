package ij.imagej2;

import ij.plugin.SumImagesByRules;
import org.scijava.command.Command;
import org.scijava.plugin.Plugin;

@Plugin(type = Command.class, menuPath = "Plugins>MAUD>Batch>Sum images by rules")
public class SumImagesByRulesCommand implements Command {

  @Override
  public void run() {
    new SumImagesByRules().runForCommand();
  }
}
