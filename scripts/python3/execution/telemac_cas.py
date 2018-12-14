"""
Class for Telemac steering file manipulation
"""

from execution.tools import KEY_COMMENT, EMPTY_LINE, KEY_EQUALS, VAL_EQUALS, \
                            KEY_NONE, convert_to_type, check_type, format72
from execution.telemac_dico import TelemacDico
import re
from os import path

class TelemacCas(object):
    """
    Class to hanlde a Telemac-mascaret steering file
    """

    def __init__(self, file_name, dico_file):
        """
        Init of the class

        @param file_name (string) Name of the steering file
        """
        self.file_name = file_name
        #TODO: Add identification of the module
        self.values = {}
        self.lang = ''
        self.in_files = {}
        self.out_files = {}
        self.dico = TelemacDico(dico_file)

        # Reading data from file
        self._parse_cas()
        # Getting language info
        self._identify_lang()
        # Checking that all the keyword are from the dictionary
        self._check_content()
        # Convert content according to its type
        self._convert_values()
        # Identify input and ouput files
        self._set_io_files()

    def _parse_cas(self):
        """
        Parse the steering file and identify (key, value)
        And updates self.values according to the pairs identified
        """
        lines = []
        # ~~ clean ending empty lines
        with open(self.file_name, 'r') as f:
            for line in f.readlines():
                # Remove trailing spaces (left and right) and \n
                line = line.strip(' ').rstrip('\n')
                # not adding empty lines
                if line != '':
                    # Skipping &key (&ETA, &FIN...)
                    if line[0] == '&':
                        continue
                    else:
                        lines.append(line)

        # ~~ clean comments
        core = []
        for line in lines:
            line = line.replace('"""', "'''")\
                       .replace('"', "'")\
                       .replace("''", '"')
            proc = re.match(KEY_COMMENT, line+'/')
            line = proc.group('before').strip() + ' '
            proc = re.match(EMPTY_LINE, line)
            if not proc:
                core.append(line)

        # Creates a one line of the cleaned up steering
        cas_stream = (' '.join(core))
        # ~~ Matching keword -> values
        while cas_stream != '':
            # ~~ Matching keyword
            proc = re.match(KEY_EQUALS, cas_stream)
            if not proc:
                raise Exception([\
                  {'name':'scan_cas',
                   'msg':' Error while parsing steering file {} '
                         'incorrect line:\n{}'\
                         .format(self.file_name, cas_stream[:100])}])
            keyword = proc.group('key').strip()
            cas_stream = proc.group('after')    # still hold the separator
            # ~~ Matching value
            proc = re.match(VAL_EQUALS, cas_stream)
            if not proc:
                raise Exception([{'name':'scan_cas',
                                  'msg':'no value to keyword '+keyword}])
            val = []
            # The value can be on multiple lines
            while proc:
                if proc.group('val') == '"':
                    val.append('')
                else:
                    val.append(proc.group('val').replace("'", ''))
                cas_stream = proc.group('after')    # still hold the separator
                proc = re.match(VAL_EQUALS, cas_stream)
            # Updating the value with the last one read
            self.values[keyword] = val

    def _identify_lang(self):
        """
        Identifying the language of the steering file
        """
        # Identifying language
        # Looping on all the keywords of the steering file
        # And looking for the first keyword that is in only french/english
        for key in self.values:
            # Skipping keyword that are the same in french and english
            if key in self.dico.fr2gb and key in self.dico.gb2fr:
                continue
            if key in self.dico.fr2gb:
                self.lang = 'fr'
            else:
                self.lang = 'en'
            break

    def _check_content(self):
        """
        Checks that all the keywords are from the dictionary
        """
        if self.lang == 'en':
            key_list = self.dico.gb2fr
        else:
            key_list = self.dico.fr2gb

        for key in self.values:
            if key not in key_list:
                raise Exception(\
                    "Unknown keyword {} in steering file {}"\
                    .format(key, self.file_name))

    def _convert_values(self):
        """
        Convert string value to its Python type and replace key by english key

        @param keyword (string) Name of the dico keyword
        @param value (string) Value given in the case file

        @return Value in its proper type (int/float/boolean/string)
        """


        # Updating values dict
        # Converting value and translating key if necessary
        for keyword in list(self.values.keys()):
            value = self.values[keyword]
            if self.lang == 'en':
                gb_keyword = keyword
            else:
                gb_keyword = self.dico.fr2gb[keyword]

            key_info = self.dico.data[gb_keyword]

            # Convert according to type of the keyword
            if self.lang == 'fr':
                # All keys in values are to be in english
                del self.values[keyword]

            self.values[gb_keyword] = convert_to_type(key_info['TYPE'], value)

    def _set_io_files(self):
        """
        Detect input and ouput files from the steergin file data
        Checks that input files exists as well
        """
        for key in self.values:
            # Identify a file keyword (they have a SUBMIT key)
            key_data = self.dico.data[key]
            if 'SUBMIT' in key_data:
                # input file
                if 'LIT' in key_data['SUBMIT']:
                    self.in_files[key] = key_data['SUBMIT']
                    val = self.values[key].strip("'")
                    if not path.exists(val):
                        raise Exception(\
                            "In {} missing file for {}:\n {}"\
                            .format(self.file_name, key, val))
                # output file
                if 'ECR' in key_data['SUBMIT']:
                    self.out_files[key] = key_data['SUBMIT']

    def write(self, cas_file):
        """
        Write content of class in ascii for into a file
        """
        with open(cas_file, 'w') as f:
            for key, val in self.values.items():
                if self.lang == 'fr':
                    real_key = self.dico.gb2fr[key]
                else:
                    real_key = key
                if isinstance(val, list):
                    s_val = [repr(item) for item in val]
                    string = "{} = {}\n".format(real_key, ";".join(s_val))
                    if len(string) < 73:
                        f.write(string)
                    else:
                        string = "{} = \n{}\n".format(real_key,
                                                      ";\n".join(s_val))
                        f.write(string)
                else:
                    string = "{} = {}\n".format(real_key, repr(val))
                    if len(string) < 73:
                        f.write(string)
                    else:
                        string = "{} =\n{}\n".format(real_key,
                                                     format72(repr(val)))
                        f.write(string)

    def write_fr_gb(self):
        """
        Write an english and french version of the steering file
        """
        #TODO: Merge with write(when added ordered write)
        with open(self.file_name, 'r') as f:
            cas_lines = f.readlines()

        core = []
        for i in range(len(cas_lines)):
            # ~~> scan through to remove all comments
            cas_lines[i] = cas_lines[i].replace('"""', "'''").replace('"', "'")
            proc = re.match(KEY_COMMENT, cas_lines[i]+'/')
            head = proc.group('before').strip()
            core.append(head)
        cas_stream = ' '.join(core)

        fr_lines = []
        gb_lines = []
        for cas_line in cas_lines:

            # ~~> split comments
            cas_line = cas_line.replace('"""', "'''").replace('"', "'")
            proc = re.match(KEY_COMMENT, cas_line)
            head = proc.group('before').strip()
            # /!\ is not translated
            tail = proc.group('after').strip()
            # ~~ special keys starting with '&'
            proc = re.match(KEY_NONE, head+' ')
            if proc:
                head = ''
                tail = cas_line.strip()
            frline = head
            gbline = head

            if head != '' and cas_stream == '':
                raise Exception([\
                   {'name':'translate_cas',
                    'msg':'could not translate this cas file after the line:\n'+
                          head}])
            # ~~> this is a must for multiple keywords on one line
            while cas_stream != '':
                proc = re.match(KEY_EQUALS, cas_stream)
                if not proc:
                    raise Exception([\
                       {'name':'scan_cas',
                        'msg':'... hmmm, did not see this one coming ...\n    '\
                                'around there :'+cas_stream[:100]}])
                keyword = proc.group('key').strip()
                if keyword not in head:
                    break  # move on to next line

                # ~~> translate the keyword
                head = head.replace(keyword, '', 1)
                if keyword.upper() in self.dico.gb2fr:
                    frline = frline.replace(\
                            keyword,
                            self.dico.gb2fr[keyword],
                            1)
                if keyword.upper() in self.dico.fr2gb:
                    gbline = gbline.replace(\
                            keyword,
                            self.dico.fr2gb[keyword],
                            1)

                # ~~> look for less obvious keywords
                cas_stream = proc.group('after')    # still hold the separator
                proc = re.match(VAL_EQUALS, cas_stream)
                if not proc:
                    raise Exception([{'name':'translate_cas',
                                      'msg':'no value to keyword: '+keyword}])
                while proc:
                    cas_stream = proc.group('after')
                    proc = re.match(VAL_EQUALS, cas_stream)

            # final append
            fr_lines.append(frline + tail)
            gb_lines.append(gbline + tail)

        # ~~ print FR and GB versions of the CAS file
        base, ext = path.splitext(self.file_name)
        fr_name = base+"_fr"+ext
        gb_name = base+"_en"+ext
        with open(fr_name, 'w') as f:
            f.write('\n'.join(fr_lines))
        with open(gb_name, 'w') as f:
            f.write('\n'.join(gb_lines))

    def get(self, key, default=None):
        """
        Return value for a given keyword.
        key can be in any language.

        @param key (string) Name of the keyword (french or english)
        @param default (list/int/float/boolean/string) if not None, Value
        returned if key not in case
        """
        # Get english version of the keyword
        if key not in self.dico.fr2gb and key not in self.dico.gb2fr:
            if default != None:
                return default
            else:
                raise Exception("keyword: {} not in dictionary".format(key))
        # Getting english keyword
        gb_key = self.dico.fr2gb.get(key, key)

        # Not the same default in french and english
        if self.lang == 'fr':
            defaut_name = "DEFAUT"
        else:
            defaut_name = "DEFAUT1"

        key_data = self.dico.data[gb_key]

        # default value
        dico_default = key_data.get(defaut_name, None)

        # returning value from steergin if there is one default otherwise
        return self.values.get(gb_key, dico_default)

    def set(self, key, val, convert=False):
        """
        Set value of key in steering file

        @param key (string) Name of the keyword
        @param val (list/int/boolean/float) Value to set the keyword to
        @param convert (boolean) If true val in string and need to be converted
        """
        # Get english version of the keyword
        if key not in self.dico.fr2gb and key not in self.dico.gb2fr:
            raise Exception("keyword: {} not in dictionary".format(key))
        gb_key = self.dico.fr2gb.get(key, key)

        # Checking value type
        var_type = self.dico.data[gb_key]['TYPE']

        # Converting if ask for
        if convert:
            new_val = convert_to_type(var_type, val)
        else:
            new_val = val

        if not check_type(var_type, new_val):
            raise Exception(\
                    "Value to set on {} is not of type {} but of type {}"\
                    .format(key, var_type, type(new_val)))

        self.values[gb_key] = new_val

    def __str__(self):
        """ str function """
        string = "~~ " + self.file_name + "\n"
        string = "   Language: " + self.lang + "\n"
        for key, val in self.values.items():
            string += "{} = {}\n".format(key, val)
        string += "input files:\n"
        for key in self.in_files:
            string += "  " + self.values[key].strip("'") + "\n"
        string += "output files:\n"
        for key in self.out_files:
            string += "  " + self.values[key].strip("'") + "\n"

        return string

if __name__ == "__main__":
    DICO_NAME = "/home/B61570/opentelemac/git/trunk/sources/telemac2d/telemac2d.dico"
    TEST = TelemacDico(DICO_NAME)
    del TEST
    DICO_NAME = "/home/B61570/opentelemac/git/trunk/sources/telemac3d/telemac3d.dico"
    TEST = TelemacDico(DICO_NAME)
    del TEST
    DICO_NAME = "/home/B61570/opentelemac/git/trunk/sources/tomawac/tomawac.dico"
    TEST = TelemacDico(DICO_NAME)
    del TEST
    DICO_NAME = "/home/B61570/opentelemac/git/trunk/sources/sisyphe/sisyphe.dico"
    TEST = TelemacDico(DICO_NAME)
    del TEST
    DICO_NAME = "/home/B61570/opentelemac/git/trunk/sources/artemis/artemis.dico"
    TEST = TelemacDico(DICO_NAME)
    del TEST
    DICO_NAME = "/home/B61570/opentelemac/git/trunk/sources/waqtel/waqtel.dico"
    TEST = TelemacDico(DICO_NAME)
    del TEST
    DICO_NAME = "/home/B61570/opentelemac/git/trunk/sources/khione/khione.dico"
    TEST = TelemacDico(DICO_NAME)
    del TEST
    DICO_NAME = "/home/B61570/opentelemac/git/trunk/sources/postel3d/postel3d.dico"
    TEST = TelemacDico(DICO_NAME)
    del TEST
    DICO_NAME = "/home/B61570/opentelemac/git/trunk/sources/stbtel/stbtel.dico"
    TEST = TelemacDico(DICO_NAME)
    del TEST
    CAS = TelemacCas("t2d_gouttedo.cas", DICO_NAME)
    print(CAS)
    print('PARALLEL PROCE: ', CAS.get('PARALLEL PROCESSORS'))
    CAS.set('PARALLEL PROCESSORS', 4)
    print('PARALLEL PROCE: ', CAS.get('PARALLEL PROCESSORS'))
    print('DEBUGGER:', CAS.get('DEBUGGER'))
    print('TITLE', CAS.get('TITLE'))
    print('TITRE', CAS.get('TITRE'))
    print('SOLVER ACCURACY', CAS.get('SOLVER ACCURACY'))
    print('TYPE OF ADVECTION', CAS.get('TYPE OF ADVECTION'))
