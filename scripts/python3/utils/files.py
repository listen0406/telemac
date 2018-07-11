r"""
    @note ... this work is based on a collaborative effort
    of the Telemac-Mascaret consortium

    @history 15/11/2011 -- Sebastien E. Bourban
            Addition of diffTextFiles, a differential tool, which is
            called in the main.

    @history 15/11/2011 -- Sebastien E. Bourban
            Addition of moveFile.

    @history 15/11/2011 -- Sebastien E. Bourban
            Addition of a progress bar to the putFileContent and addFileContent
            methods -- had to write by line, instead of just one.

    @history 04/06/2012 -- Fabien Decung
            Extension of getTheseFiles to include subdirectories of source/.

    @history 31/05/2012 -- Sebastien E. Bourban
            Addition of a simple unzipping method (unzip)

    @history 15/04/20124-- Sebastien E. Bourban
            function isNewer now processes files within a directory also.

    @brief
"""
from __future__ import print_function

# _____          ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
import sys
import shutil
import time
import difflib
import codecs
from os import path, walk, mkdir, getcwd, chdir, remove, rmdir, listdir,\
                    stat, makedirs
try:
    from os import symlink
    SYMLINK_AVAIL = True
except ImportError:
    SYMLINK_AVAIL = False
import errno
from fnmatch import fnmatch
import zipfile
from distutils.archive_util import make_archive
from distutils.dep_util import newer
from urllib.request import urlopen, Request
from urllib.error import HTTPError

# ~~> dependencies towards other modules
sys.path.append(path.join(path.dirname(sys.argv[0]), '..'))  # clever you !
from utils.progressbar import ProgressBar
from utils.messages import filterMessage

# _____                   __________________________________________
# ____/ Global Variables /_________________________________________/
#


def checkSymLink(use_link):
    """
    Checking if symlink is available
    @param use_link(boolean) option link instead of copy in the temporary folder
    @return (boolean)
    """
    return SYMLINK_AVAIL and use_link


# _____                  ___________________________________________
# ____/ General Toolbox /__________________________________________/
#

def addToList(lst, name, value):
    """
    Add item to dictionary
    @param lst(dictionnary) list
    @param name(???) key
    @param value(???) adding value
    @return (dictionary) updating lst
    """
    if lst.get(name) is not None:
        if value not in lst[name]:
            lst[name].append(value)
    else:
        lst.update({name: [value]})
    return lst


def getTheseFiles(root, exts):
    """@brief Make a list of all files in root that have
        the extension in [ext]
        -- Return the list
        @param (string) path root
        @param (string) extension file
        @return (list) files list
    """
    root = root.strip()
    files = []
    if path.exists(root):
        # @note FD@EDF : allow scan of subdirectories...
        # @note SEB@HRW : there must be aother way -- walk is too long
        for dirpath, _, filenames in walk(root):
            break
        for fle in filenames:
            for ext in exts:
                _, tail = path.splitext(fle)
                if tail.lower() == ext.lower():
                    files.append(path.join(dirpath, fle))
    return files


def isNewer(nfile, ofile):
    """
        Evaluate whether one file is more recent than the other
        Return 1 is ofile exists and is more recent than nfile, 0 otherwise
        > newer(ofile,nfile) is True if ofile exists and is more recent than
        nfile
        @param nfile(string) new file
        @param ofile(string) old file or directory
        @return (integer) Return 1 is ofile exists and
        is more recent than nfile, 0 otherwise
    """
    # TODO: use of newer_group for the second part of the test.
    i = 1
    if path.isfile(ofile):
        if newer(ofile, nfile):
            i = 0
    elif path.isdir(ofile):
        for fle in listdir(ofile):
            if path.isfile(path.join(ofile, fle)):
                if newer(path.join(ofile, fle), nfile):
                    i *= 0
    return 1 - min(i, 1)


def getFileContent(fle):
    """
    Read fle file
    @param fle(string) file
    @return ilines(list) content line file
    """
    ilines = []
    SrcF = codecs.open(fle, 'r', encoding='utf-8')
    for line in SrcF:
        ilines.append(line)
    SrcF.close()
    return ilines


def putFileContent(fle, lines):
    """
    put line to file
    @param fle(string) file
    @param lines(string) adding line
    @return nothing
    """
    if path.exists(fle):
        remove(fle)
    SrcF = open(fle, 'wb')
    if len(lines) > 0:
        ibar = 0
        pbar = ProgressBar(maxval=len(lines)).start()
        if sys.version_info[0] == 3:
            SrcF.write(bytes((lines[0].rstrip()).replace('\r', '').replace('\n\n',
                       '\n'), 'utf-8'))
        else:
            SrcF.write((lines[0].rstrip()).replace('\r', '').replace('\n\n',
                       '\n'))
        for line in lines[1:]:
            pbar.update(ibar)
            ibar += 1
            if sys.version_info[0] == 3:
                SrcF.write(bytes('\n'+(line.rstrip()).replace('\r', '')
                                 .replace('\n\n', '\n'), 'utf-8'))
            else:
                SrcF.write('\n'+(line.rstrip()).replace('\r', '')
                           .replace('\n\n', '\n'))
        pbar.finish()
    SrcF.close()
    return


def addFileContent(fle, lines):
    """
    Add line to file
    @param fle(string) file
    @param lines(string) adding line
    @return nothing
    """
    SrcF = open(fle, 'ab')
    ibar = 0
    pbar = ProgressBar(maxval=len(lines)).start()
    for line in lines[0:]:
        ibar += 1
        pbar.update(ibar)
        if sys.version_info[0] == 3:
            SrcF.write(bytes('\n'+(line.rstrip()).replace('\r', '')
                             .replace('\n\n', '\n'), 'utf-8'))
        else:
            SrcF.write('\n'+(line.rstrip()).replace('\r', '')
                       .replace('\n\n', '\n'), 'utf-8')
    pbar.finish()
    SrcF.close()
    return


def createDirectories(po):
    """
    create  directories tree
    @param po(string) directory
    @return nothing
    """
    pr = po
    pd = []
    while not path.isdir(pr):
        pd.append(path.basename(pr))
        pr = path.dirname(pr)
    while pd != []:
        pr = path.join(pr, pd.pop())
        mkdir(pr)
    return


def symlinkFile(src, dest):
    """ Copy a file to its destination
        @param src(string) source file
        @param dest(string) target file
    """
    # If link already exist overwrite it
    try:
        symlink(src, dest)
    except OSError as e:
        if e.errno == errno.EEXIST:
            remove(dest)
            symlink(src, dest)


def copyFiles(pi, po):
    """
    Copy files
    @param pi(string) source directory
    @param po(string) target directory
    @return:
    """
    ld = listdir(pi)
    ibar = 0
    pbar = ProgressBar(maxval=len(ld)).start()
    for f in ld:
        if path.isfile(path.join(pi, f)):
            shutil.copy(path.join(pi, f), po)
        pbar.update(ibar)
        ibar += 1
    pbar.finish()
    return


def copyFile(fi, po):
    """
    Copy one file to directory
    @param fi(string) source file
    @param po(string) target directory
    @return nothing
    """
    if path.exists(path.join(po, path.basename(fi))):
        remove(path.join(po, path.basename(fi)))
    if path.isfile(fi):
        shutil.copy(fi, po)
    return


def copyFile2File(fi, fo):
    """
    Copy one file to file
    @param fi(string) source file
    @param fo(string) target file
    @return nothing
    """
    if path.exists(path.join(path.dirname(fo), path.basename(fi))):
        remove(path.join(path.dirname(fo), path.basename(fi)))
    if path.isfile(fi):
        shutil.copy(fi, fo)
    return


def moveFile(fi, po):
    """
    Move file to directory
    @param fi(string) source file
    @param po(string) target directory
    @return nothing
    """
    if path.exists(path.join(po, path.basename(fi))):
        try:
            remove(path.join(po, path.basename(fi)))
        except BaseException:
            time.sleep(5)  # /!\ addition for windows operating system
            try:
                remove(path.join(po, path.basename(fi)))
            except Exception as e:
                raise Exception([filterMessage({
                    'name': 'moveFile::remove',
                    'msg': 'I could not remove your existing file: '+fi},
                    e, True)])
    if path.exists(fi):
        try:
            shutil.move(fi, po)
        except BaseException:
            time.sleep(5)  # /!\ addition for windows operating system
            try:
                shutil.move(fi, po)
            except Exception as e:
                raise Exception([filterMessage({
                        'name': 'moveFile::shutil.move',
                    'msg': 'I could not move your file: ' + fi
                           + '\n   ... maybe the detination exists?'}, e, True)])
    return


def moveFile2File(fi, fo):
    """
    Move file to file
    @param fi(string) source file
    @param fo(string) target file
    @return nothing
    """
    if fo == fi:
        return
    if path.exists(fo):
        try:
            remove(fo)
        except BaseException:
            time.sleep(5)  # /!\ addition for windows operating system
            try:
                remove(fo)
            except Exception as e:
                raise Exception([filterMessage({
                    'name': 'moveFile2File::remove',
                    'msg': 'I could not remove your existing file: '+fo},
                    e, True)])
    if path.exists(fi):
        try:
            shutil.move(fi, fo)
        except BaseException:
            time.sleep(5)  # /!\ addition for windows operating system
            try:
                shutil.move(fi, fo)
            except Exception as e:
                raise Exception([filterMessage({
                    'name': 'moveFile2File::shutil.move',
                    'msg': 'I could not move your file: ' + fi
                           + '\n   ... maybe the detination exists?'}, e, True)])
    return


def removeDirectories(root):
    """
        Walk through the directory structure available from the root
        and removes everything in it, including the root
        @param root(string) directory structure to remove
        @retrun nothing
    """
    for p, pdirs, pfiles in walk(root, topdown=False):
        for f in pfiles:
            remove(path.join(p, f))
        for d in pdirs:
            try:
                rmdir(path.join(p, d))
            except BaseException:
                time.sleep(5)  # /!\ addition for windows operating system
                rmdir(path.join(p, d))
    try:
        rmdir(root)
    except BaseException:
        time.sleep(5)  # /!\ addition for windows operating system
        rmdir(root)
    return


def checkSafe(fi, safe, ck):
    """
    Check
    @param fi(string) file to check
    @param safe(string) directory to check
    @param ck(integer) ???? todo
    @return (boolean) True if file exists
    """
    fo = path.join(safe, path.basename(fi))
    if not path.exists(fo):
        return True
    if isNewer(fi, fo) == 1 and ck < 2:
        return False
    remove(fo)
    return True


def matchSafe(fi, ex, safe, ck):
    """
    ???????? todo
    @param fi(string) file to check
    @param ex(string) pattern file to check
    @param safe(string) directory to check
    @param ck(integer) ???? todo
    @return (boolean) True if file exists
    """
    # ~~> list all entries
    for dp, _, filenames in walk(safe):
        break
    if filenames == []:
        return True
    # ~~> match expression
    exnames = []
    for fo in filenames:
        if fnmatch(fo, ex):
            if ck > 1:  # TODO: try except if file access not granted
                try:
                    remove(path.join(dp, fo))
                except BaseException:
                    time.sleep(5)  # /!\ addition for windows operating system
                    try:
                        remove(path.join(dp, fo))
                    except Exception as e:
                        raise Exception([filterMessage({
                            'name': 'matchSafe::remove',
                            'msg': 'I could not remove your existing file: '
                                   + path.join(dp, fo)}, e, True)])
                continue
            exnames.append(path.join(dp, fo))
    if exnames == []:
        return True
    # ~~> check if newer files
    found = False
    for fo in exnames:
        if isNewer(fi, fo) == 0:
            found = True
    if not found:
        return False
    # ~~> remove all if one older
    for fo in exnames:
        remove(fo)
    return True

# _____                  ___________________________________________
# ____/ Archive Toolbox /__________________________________________/
#


def tel_zip(zname, bname, form):
    """
    bname is a the root directory to be archived --
    Return the name of the archive, zname, with its full path --
    form can be either 'zip', 'gztar' ... read from the config file

    @param zname(string) archive name
    @param bname(string) file or directory to archive
    @param form(string) archive format

    @return zipfile(string) name of the archive, zname, with its full path
    """
    cpath = getcwd()
    chdir(path.dirname(bname))
    zip_file = make_archive(zname, form, base_dir=path.basename(bname))
    chdir(cpath)
    return zip_file


def zipsortie(sortie):
    """
        zip files and remove virtually all of them !
        @param sortie() output to archive
        @return zname(string) name of the archive
    """
    head, tail = path.splitext(path.basename(sortie))
    zname = head + '.zip'
    if path.dirname(sortie) != '':
        for dirname, _, filenames in walk(path.dirname(sortie)):
            break
    else:
        for dirname, _, filenames in walk('.'):
            break
    cpath = getcwd()
    chdir(dirname)
    z = zipfile.ZipFile(zname, 'a', compression=zipfile.ZIP_DEFLATED,
                        allowZip64=True)
    for filename in filenames:
        if head == filename[:len(head)] and tail == path.splitext(filename)[1]:
            z.write(filename)
            if filename != path.basename(sortie):
                remove(filename)
    chdir(cpath)
    return zname


def unzip(zip_name, bname):
    """
        bname is a the root directory where the archive is to be extracted --
        @param zip_name(string) archive file
        @param bname(string) target directory
        @return nothing
    """
    z = zipfile.ZipFile(path.realpath(zip_name), 'r')
    cpath = getcwd()
    chdir(bname)
    for f in z.namelist():
        if f.endswith('/'):
            if not path.exists(f):
                makedirs(f)
        else:
            z.extract(f)
    chdir(cpath)
    return

# _____               ______________________________________________
# ____/ Diff Toolbox /_____________________________________________/
#


def diffTextFiles(fFile, tFile, options):
    """ Command line interface to provide diffs in four formats:

    * ndiff:    lists every line and highlights interline changes.
    * context:  highlights clusters of changes in a before/after format.
    * unified:  highlights clusters of changes in an inline format.
    * html:     generates side by side comparison with change highlights.
    @param fFile(string)
    @param tFile(string)
    @param options(string)
    @return Nothing
    """
    # we're passing these as arguments to the diff function
    fDate = time.ctime(stat(fFile).st_mtime)
    tDate = time.ctime(stat(tFile).st_mtime)
    fLines = getFileContent(fFile)
    tLines = getFileContent(tFile)

    if options.unified:
        return difflib.unified_diff(fLines, tLines,
                                    fFile, tFile, fDate, tDate,
                                    n=options.ablines)
    elif options.ndiff:
        return difflib.ndiff(fLines, tLines)
    elif options.html:
        return difflib.HtmlDiff().make_file(fLines, tLines,
                                            fFile, tFile,
                                            context=options.context,
                                            numlines=options.ablines)
    else:
        return difflib.context_diff(fLines, tLines,
                                    fFile, tFile, fDate, tDate,
                                    n=options.ablines)

    return

# _____                      _______________________________________
# ____/ Internet connection /______________________________________/
#


def isOnline(url='http://www.opentelemac.org/', timeout=5):
    """
    Check url
    @param url(string) url
    @param timeout(integer) timeout
    @return:
    """
    try:
        urlopen(url, timeout=timeout)
        return True
    except URLError:
        print("... could not connect through to the internet.")
    return False

# _____             ________________________________________________
# ____/ MAIN CALL  /_______________________________________________/
#


__author__ = "Sebastien Bourban"
__date__ = "$19-Jul-2010 08:51:29$"
