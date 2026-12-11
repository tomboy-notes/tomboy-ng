Download\_Release
===========



**tomboy-ng v0.43 Release Page**
========


<sub>Don't edit this file, its generated from Releases.note in doc dir, converted to md and processed by releasepage tool.</sub>



Downloads and information for specific platforms further down the page.



**Index**
========
   * [Release Notes](https://github.com/tomboy-notes/tomboy-ng/wiki/Download\_Release#Release-Notes)

   * [Windows Downloads](https://github.com/tomboy-notes/tomboy-ng/wiki/Download\_Release#Windows)

   * [MacOS Downloads](https://github.com/tomboy-notes/tomboy-ng/wiki/Download\_Release#MacOS)

   * [Linux Downloads](https://github.com/tomboy-notes/tomboy-ng/wiki/Download\_Release#Linux)



**Release Notes**
========


   * On Linux, no support except for gtk2 for distributions earlier then 2022, that is ones using glibc 2.33 or earlier. See heading "The libc issue" below.

   * Linux Qt6 versions no longer depend on a **versioned** libqt6pas6 library. Debian has invented its own versioning system for this library in conflict with the Lazarus Developer's model. This means tomboy-ng-qt6 will install (but might fail to run) on older systems, unlikely to be a problem, such older systems probably did not have an appropriate Qt6.

   * On Linux, an experimental GTK3 release, I have been using it for several months.

   * On all platforms, support for Misty, a new, web based Sync Server. Not packaged with tomboy-ng but available from its github page. Sync between different machines running tomboy-ng. At this stage, no on-line reading or editing of notes.

   * A number of bug fixes including : Qt versions now internally forced to use xcb to avoid Wayland problems; strikethrough fix; better triple click operation.





   * Allow --disableaccurateform switch to appear in Qt5/6 help page. Use for RasPiOS (others ?) to prevent a small, non-responsive window appearing when you start tomboy-ng. Why ?  Ask the RasPiOS developers. This switch is included in your desktop file so not needed when starting from menus.

   * Tab key now creates Bullet or extends an existing Bullet (or extends an existing Indent).

   * Shift-Tab to reduce Bullet or Indent.

   * Ctrl-Tab to create Indent (but only one paragraph at a time).

   * Indent now more compatible with original Tomboy. You can now open an note from the old Tomboy and indents at the start of a paragraph will appear as intended. However, indents (ie tabs) in the middle of a paragraph will not, eg, create columns of text.

   * Github Sync now allows tokens without an expiry date.

   * New command line option, -c, to create new note, eg with Operating System Hot Key.



**Linux Qt versions**
--------
   * If you use a **dark theme** with the QT5 version you should also read the man page (man tomboy-ng <enter>) or  [Dark Theme](https://github.com/tomboy-notes/tomboy-ng/wiki/Bugs-and-Known-Issues#QT5-versions-and-Dark-Theme).

   * Linux Qt5 and Qt6 packages require their respective libQtxPas libraries. Some older Linux distributions have out of date versions of these libraries, the known good ones include Ubuntu 24.04 and later, Debian Trixie and later, Fedora  41 and later and an up to date Arch based system. See below for where to get current libraries -



**If you are using a current Linux, its likely you don't need these -**

https://github.com/davidbannon/libqt5pas/releases

https://github.com/davidbannon/libqt6pas/releases





**Installation**
========


tomboy-ng is available for Linux, Mac and Windows. Some Linux Distributions have tomboy-ng in its repositories but newer releases are usually available here.



**Windows**
--------
Tested on 32bit Windows Vista and 64bit Windows 10 and 11.  Windows users should download the Windows Installer, https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-setup-0.43.exe, it works for both 32 and 64bit installs.  Windows Defender will (quite rightly) tell you it stopped an unrecognised app, warning its risky. Click "More Info" and you will see a "Run Anyway". Now you will be asked if you want to allow an unknown publisher (me!) to change your device. If you do, click yes. Depending on your build of Win11, you may need to go through a process of clicking the More Info link and Run Anyway, possibly through several stages.



**MacOS**
--------
Tested and built on an Intel based Mac Monterey but Apple Silicon (aka aarch64) is now also directly supported. Use (https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng64_0.43.dmg). Install by double clicking the .dmg file and drag the tomboy-ng icon into the nearby Applications Folder. Because I don't pay a fee to Apple, first time users will need to control click (that is, hold the Control Key down and click) the tomboy-ng icon in Applications and select "Open".



On macOS 15 and later, it has become even harder to launch non-codesigned installers and applications. Here's an explanation of what you have to do: https://www.idownloadblog.com/2024/08/07/apple-macos-sequoia-gatekeeper-change-install-unsigned-apps-mac/ . I'd like to point out that a malware writer, who stands to make a lot of money from his project, is quite likely to pay Apple a signing fee. On the other hand, I make no money from this project and cannot justify paying an arbitrary fee to Apple.



This is a "Universal Package", will install on both Intel based and ARM64 based systems.



**Linux**
========
Linux users need to be a bit careful about which version they download. With quite a range of Distributions,  Desktops, 32bit and 64bit and GTK2, GTK3, Qt5 Qt6 to cater for, its not easy ! The Qt5 version requires Qt5.12 (preferably Qt5.15) or later and 64bit, easy on any modern distro. The GTK version, needs GTK2, pre installed on some Distros but disappearing from newer ones. For x86\_64 (most Intel or AMD based systems) the experimental GTK3 package is also available (a user of the Enlightenment Desktop has reported problems)



**Quick Linux Downloads**
--------


For people who don't want to read my beautiful prose below, here are the possible Linux downloads all in one place (I really don't mind, very much.)



**Deb Packages, Debian, Ubuntu, Linux Mint etc**

x86\_64 64 bit  -   [gtk2](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng_0.43-0_amd64.deb)  -   [gtk3](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng_0.43-0_amd64GTK3.deb)  -  [Qt5](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng_0.43-0_amd64Qt5.deb)  -   [Qt6](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng_0.43-0_amd64Qt6.deb)

x86 32 bit -  [gtk2](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng_0.43-0_i386.deb)  -  [Qt5](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng_0.43-0_amd64Qt5.deb)

Raspberry Pi aarch 64 bit  -  [Qt5](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng_0.43-0_arm64Qt5.deb)  -  [Qt6 64bit]($$DEB64ARMQT6$$)

Raspberry Pi armhf 32 bit  -   [gtk2](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng_0.43-0_armhf.deb)  - [Qt5](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng_0.43-0_armhfQt5.deb)



**RPM Packages, Fedora, RedHat, SUSE, Mageia etc**

x86\_64 64 bit  -  [gtk2](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-0.43-1.x86_64.rpm)  - [gtk3](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-GTK3-0.43-1.x86_64.rpm)  -  [Qt5](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-Qt5-0.43-1.x86_64.rpm)  -  [Qt6](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-Qt6-0.43-1.x86_64.rpm)

x86 32 bit  -  [Qt5](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-Qt5-0.43-1.i686.rpm)



**Pacman packages, Arch, Endeavour, Manjaro etc.**

x86\_64 64 bit  -  [Qt5](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-0.43-1-Qt5-x86_64.pkg.tar.zst)  -  [Qt6](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-0.43-1-Qt6-x86_64.pkg.tar.zst)



**AppImage - most x86\_64 distros.**

[Qt5](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-x86_64-Qt5.AppImage) and  [Qt6](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-x86_64-Qt6.AppImage)



In most cases above, I can make other combinations if its important to you. Just ask !



**The Libc Issue.**
--------
Older Linux systems, such as Ubuntu 20.04, Debian Bullseye, Fedora 37 use an older glibc that is incompatible with how I now compile tomboy-ng. If you need a tomboy-ng to work with the older Linux Distributions, please use the gtk2 version or one of the appimage versions. Otherwise let me know and I will add in some "old distro releases". In practice other linux releases need Libc of 2.34 or later. Or use the appimage versions.

**Note**  : The pacman package is, of necessity, built on a system that used glibc v2.36 or later and the binary will not work on systems running glibc less than v2.34. In a pacman world I expect this not to be a problem but if I'm wrong, please let me know.



**AppImage**
--------
I now provide two AppImage files that can be downloaded directly, marked as executable and, possibly run directly without any further install.  There are a few things to note -

   * Will work on older Linux Distros, see "The LibC Issue" above.

   * Like all AppImages, the download will need to be marked executable, the download process removes that attribute.

         $>chmod u+x tomboy-ng--x86\_64-Qt5.AppImage <enter>
   * On some Desktops, the app is not permitted to see your desktop colour theme. Might be a problem for dark theme users.

   * Both packages are around 35Meg

   * On newer Ubuntu systems, the app may fail to start with a message mentioning fuse, a library to allow user level file system mounting. (Ubuntu of course have their own bundling system, Snaps.)  The necessary library is easily added

         $>sudo apt install install libfuse2t64 <enter>
   * Argon (and reportedly other OpenSUSE systems) also need fuse, install with

         $> sudo zypper install fuse libfuse2 <enter>
   * Your feedback about the use of AppImage would be appreciated.





**Debian/Ubuntu/Linux Mint**
--------
Debian Trixie and Ubuntu 26.04 has tomboy-ng v0.42 but v0.43 fixes some important bugs and has a few new minor features.



Generally, all versions work fine but earlier distributions should use GTK2 and recent ones may use Qt6 based version.

   * Bookworm or U20.04 and earlier will only work with gtk2 [64bit](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng_0.43-0_amd64.deb)  version or AppImage, due to the LibC Issue mentioned above. Let me know if this is a problem for you.

   * 22.04 will work with GTK2  [64bit](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng_0.43-0_amd64.deb) and GTK3  [64bit](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng_0.43-0_amd64GTK3.deb) versions and with Qt5 [64bit](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng_0.43-0_amd64Qt5.deb) if you manually install libQt5Pas1 as mentioned above.

   * Trixie and U24.04 and beyond, I suggest the the Qt5 [64bit QT]($$DEB64QT$$) version or Qt6 [64bit QT](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng_0.43-0_amd64Qt6.deb) version.



On Debian or Ubuntu, you can install the appropriate package in one of several way  -



   * **Earlier versions, recommended, install gdebi first**.  Its available from your normal repos and is easy and reliable. Then download the appropriate tomboy-ng package, your browser will direct it to Gdebi. Sadly gdebi is dependent on gtk2 and does not seem to be getting updates.

   * Depending on your version, you may be able to download and get directed to another tool to install, perhaps Software Installer, it probably will not work.

   * Thirdly, this will work almost universally, click on the appropriate link, download and save the file. Use  the following apt command (note the './' in front of the filename, you must explicitly state the location of the file, else apt will look in its own repositories). Adjust the deb name for your specific downloaded file -



Like this -

    sudo apt install ./tomboy-ng\_0.43-0\_amd64.deb [enter]


**Note** : If you wish to file sync to a SMB: network share, open that connection before configuring tomboy-ng sync. If you cannot see it in the File Dialog, you probably will need to install gvfs and gvfs-fuse (but bookworm seems to have them preinstalled, good).



**Note** : If you use Gnome desktop be aware that Ubuntu will usually show the Tray Icon 'out of the box', some of the others block the System Tray icon. Please see https://github.com/tomboy-notes/tomboy-ng/wiki/System-Tray-on-Linux .



**Fedora**
--------
Tested on Fedora 38, 39, 40 and 41. Generally, earlier Fedora the [GTK2 32bit](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-0.43-1.i686.rpm) or [GTK2 64bit](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-0.43-1.x86_64.rpm) version is recommended. The experimental  [GTK3 64bit](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-GTK3-0.43-1.x86_64.rpm) is an alternative. Newer versions could also consider Qt5 [64bit QT](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-Qt5-0.43-1.x86_64.rpm) version or Qt6 [64bit QT](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-Qt6-0.43-1.x86_64.rpm) version. If using Qt5 or Qt6 with Fedora 41 or earlier, see the "Linux Qt5 and Qt6 Libraries" section above.



To install, please click on appropriate link, download and save, then use the yum or dnf command, eg -



    sudo yum localinstall ./tomboy-ng-Qt5-0.43-1.x86\_64.rpm [enter]


**Fedora's default install is based on Gnome** and  recent Gnome versions block the System Tray icon. Please see https://github.com/tomboy-notes/tomboy-ng/wiki/System-Tray-on-Linux .  Other flavours of Fedora (eg  **Plasma, Cinnamon, XFce**) all seem happy to display the System Tray Icon.









**Arch and Manjaro**
--------
It seems tomboy-ng is no longer in the pacman repos.

And other Linux Distributions that use the Arch, Pacman package system. I have made only a [Qt5 64bit](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-0.43-1-Qt5-x86_64.pkg.tar.zst) version and, recommended, a [Qt6 64bit](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-0.43-1-Qt6-x86_64.pkg.tar.zst) at this stage, could make other combinations if needed. Click the link, choose download and install with this command from ~/Downloads -



sudo pacman -U ./tomboy-ng-Qt5-0.43-1-x86\_64.pkg.tar.zst





**OpenSuse**
--------
Generally use the  [Qt5 64bit](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-Qt5-0.43-1.x86_64.rpm) version or  [Qt6 64bit](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-Qt6-0.43-1.x86_64.rpm) and look at https://github.com/tomboy-notes/tomboy-ng/wiki/System-Tray-on-Linux if you are using Gnome. Other Desktops should be OK with [Qt5 32bit](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-Qt5-0.43-1.i686.rpm) or [GTK2 64bit](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-0.43-1.x86_64.rpm) (early distros) or the experimental  GTK3  [64bit](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng_0.43-0_amd64GTK3.deb)  . Almost all the necessary libraries seem to be pre installed in either case. If using **Qt5 or Qt6**, see the "Linux Qt5 and Qt6 Libraries" section above.



Suse is quite pushy about signing rpm packages, more work for me and it means you need to import the **PGP signature** I have used. So, please download [tomboy-ng-GPG-KEY](https://raw.githubusercontent.com/tomboy-notes/tomboy-ng/master/package/tomboy-ng-GPG-KEY) (you may need to right click and choose "Save Link as") and run this command in the directory you downloaded to, note this is only necessary once -



    sudo rpm --import tomboy-ng-GPG-KEY [enter]


Next, to install tomboy-ng, please click on appropriate link, and if it suggests YaST2: Ruby, allow it to install, it works well.  If you receive an error message, its almost certainly because you have not yet installed the signature file mentioned above. You may prefer to download and use the zypper command -



    sudo zypper install ~/Downloads/tomboy-ngQt-0.43-1-x86\_64.rpm [enter]


**Mageia** Mageia warns you if you try to install a package who's signature it does not recognise. You can tell it not to worry and install anyway or, to put its mind at rest, download the key as described under the OpenSUSE heading above.



Just click on the appropriate tomboy rpm link [GTK2 64bit](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-0.43-1.x86_64.rpm) ,  [Qt5 64bit](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-Qt5-0.43-1.x86_64.rpm) or  [Qt6 64bit](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng-Qt6-0.43-1.x86_64.rpm) and allow Software Installer to install it for you but I found it occasionally generated an error that you don't get to see ! Try it by all means but if you don't find your tomboy-ng installed or upgraded, then revert to old fashioned way, download the file, save it, and use a command a bit like this -



    sudo -c "yum localinstall ./tomboy-ng-0.43-1.x86\_64.rpm" [enter]


   * **Mate, XFCE, KDE (ie Plasma) and Cinnamon** work fine.

   * **Mageia with Enlightenment**  is probably better with the gtk2 or Qt5 version.

   * **Mageia Gnome,** its likely that the comments relating to Fedora Gnome above apply but have not been tested.



To install, please download and save the file, then use the rpm command, note that rpm seems to require you to uninstall a previous version, doing so will not remove notes or config.  Using the **Qt5 version on Mageia** is possible if you replace its very dated version of lib64qt6pas1 with the appropriate one from https://github.com/davidbannon/libqt5pas/releases.



**Raspberry PI**
--------
Users of the official Raspberry Pi OS (previously know as Raspbian) o other deb based Linux Distros made for Raspberry Pi, can now download a deb and install it using the apt commands mentioned above.



If your Operating System is 32bit download [Qt5 32bit](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng_0.43-0_armhfQt5.deb) . If your Operating System is a 64bit download  [Qt5 64bit](https://github.com/tomboy-notes/tomboy-ng/releases/download/v0.43/tomboy-ng_0.43-0_arm64Qt5.deb). As the official RasPiOS (trixie based) uses Wayland I have dropped the gtk2 and gtk3 releases (no system tray icon).  You can start tomboy-ng with the new command line option (to suppress a small, unusable window appearing briefly) -

    $> tomboy-ng --disableaccurateform <enter>


Note, again because of Wayland, you need to use the righthand mouse button on the System Tray Icon.



I have not made Raspberry Pi rpms, seems few users.



**PPA using distros, Ubuntu, Linux Mint etc**
--------
Sadly, I am finding the effort of maintaining the tomboy-ng PPA just a bit too much. Please consider downloading from here.

<sub>Ubuntu and derivative users (of 64bit U18.04 and U20.04 to U24.04) can use a PPA to install and update this and subsequent releases of tomboy-ng.  Please see https://launchpad.net/~d-bannon/+archive/Ubuntu/ppa-tomboy-ng for details. Available a few days after release here. New in version 0.37, the PPA will not be updating the Qt5 versions until the distros have caught up with the new LibQt5Pas library. So, it will be gtk2 only and that works badly with Gnome. Sorry, not anything I can do other than suggest a manual install.</sub>
