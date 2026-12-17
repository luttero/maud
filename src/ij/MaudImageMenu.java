package ij;

import java.awt.Menu;
import java.awt.MenuBar;
import java.awt.MenuItem;
import java.util.Hashtable;

/** Registers the embedded MAUD commands with the upstream ImageJ1 menu and macro runner. */
final class MaudImageMenu {

  private static final String[][] COMMANDS = {
    {"Spectrum by linear integration", "ij.plugin.filter.SpectraProfiler"},
    {"Pattern from curved image", "ij.plugin.filter.OvalSpectraSelection"},
    {"Multi-Spectra from curved image", "ij.plugin.filter.MultiSpectraGeneration"},
    {"Multi-Spectra from normal transmission/reflection image", "ij.plugin.filter.MultiSpectraImage2D"},
    {"Multi-Spectra from flat reflection image", "ij.plugin.filter.MultiSpectraFromReflectionFlatCCD"},
    {"Multi-Spectra from linear image", "ij.plugin.filter.MultiSpectraFromLinearImage"},
    {"Open EDF image", "ij.plugin.EdfRead"},
    {"Open SIS image", "ij.plugin.SISReader"},
    {"Open KappaCCD image", "ij.plugin.KCDReader"},
    {"Open Nonius .syn image", "ij.plugin.SYNreaderNoniusKappa"},
    {"Open Bruker image", "ij.plugin.BrukerImageReader"},
    {"Open Digital Micrograph DM3 image", "ij.plugin.DM3_Reader"},
    {"Open D19 image (_LAMP)", "ij.plugin.D19ImageReader"},
    {"Open D19 ASCII image", "ij.plugin.D19ImageReaderASCII"},
    {"Convert odeiger images to tiff", "ij.plugin.FromOdeigerToTiff"},
    {"Prepare XFEL images", "ij.plugin.XFELImagesManipulator"},
    {"Sum images by rules", "ij.plugin.SumImagesByRules"}
  };

  private MaudImageMenu() {}

  static void install(ImageJ host) {
    MenuBar bar = host.getMenuBar();
    Hashtable<String, String> commands = Menus.getCommands();
    if (bar == null || commands == null) return;

    for (int i = 0; i < bar.getMenuCount(); i++) {
      if ("MAUD".equals(bar.getMenu(i).getLabel())) return;
    }
    Menu menu = new Menu("MAUD");
    for (String[] command : COMMANDS) {
      MenuItem item = new MenuItem(command[0]);
      item.addActionListener(host);
      commands.put(command[0], command[1]);
      menu.add(item);
    }
    bar.add(menu);
  }
}
