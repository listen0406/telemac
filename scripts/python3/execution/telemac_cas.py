"""
Class for Telemac steering file manipulation
"""

from execution.tools import KEY_COMMENT, EMPTY_LINE, KEY_EQUALS, VAL_EQUALS, \
                            KEY_NONE, convert_to_type, check_type, format72
from execution.telemac_dico import TelemacDico
from utils.exceptions import TelemacException
import re
from os import path


SPECIAL = ['VARIABLES FOR GRAPHIC PRINTOUTS',
           'VARIABLES FOR 3D GRAPHIC PRINTOUTS',
           'VARIABLES FOR 2D GRAPHIC PRINTOUTS',
           'VARIABLES TO BE PRINTED',
           'COUPLING WITH',
          ]

class TelemacCas(object):
    """
    Class to hanlde a Telemac-mascaret steering file
    """

    def __init__(self, file_name, dico_file, access='r'):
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
        self.access = access

        if 'w' not in self.access:
            # Reading data from file
            self._parse_cas()
            # Getting language info
            self._identify_lang()
            # Checking that all the keyword are from the dictionary
            self._check_content()
            # Convert content according to its type
            self._convert_values()
            # Checking that values are in CHOIX/CHOIX1
            self._check_choix()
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
                raise TelemacException(\
                   ' Error while parsing steering file {} '
                   'incorrect line:\n{}'\
                   .format(self.file_name, cas_stream[:100]))
            keyword = proc.group('key').strip()
            cas_stream = proc.group('after')    # still hold the separator
            # ~~ Matching value
            proc = re.match(VAL_EQUALS, cas_stream)
            if not proc:
                raise TelemacException('No value to keyword '+keyword)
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
                raise TelemacException(\
                    "Unknown keyword {} in steering file {}"\
                    .format(key, self.file_name))

    def _check_choix(self):
        """
        Check if the keyword value is in the list of choix
        """
        for key, value in self.values.items():
            # If empty value doing nothing
            if value == '' or value == []:
                continue
            # Check if we have a keyword with choices
            choix = 'CHOIX1' if self.lang == 'en' else 'CHOIX'
            if choix in self.dico.data[key]:
                list_choix = self.dico.data[key][choix]
                # Special treatment for grapchi outputs like keywords
                if key in SPECIAL:
                    if key == 'COUPLING WITH':
                        list_val = value.split(";")
                    else:
                        list_val = value.split(",")
                    for val in list_val:
                        tmp_val = str(val.strip(' 0123456789*'))
                        new_val = 'k' + tmp_val + 'i'
                        new_val2 = 'k' + tmp_val
                        new_val3 = tmp_val + 'i'
                        # Handling case of Tracer lists such as T1, T* ...
                        # Special case for gaia where you have stuff like kSi
                        # and kES where k and i are number or *
                        if not(str(val).strip(' ') in list_choix or \
                           str(val).rstrip('123456789*') in list_choix or \
                           new_val in list_choix or \
                           new_val2 in list_choix or \
                           new_val3 in list_choix):
                            raise TelemacException(\
                               "In {}: \n".format(self.file_name)+
                               "The value for {} ({})is not among the choices: \n{}"\
                               .format(key,
                                       val,
                                       list_choix))
                elif isinstance(value, list):
                    for val in value:
                        if str(val).strip(' ') not in list_choix:
                            raise TelemacException(\
                               "In {}: \n".format(self.file_name)+
                               "The value for {} ({})is not among the choices: \n{}"\
                               .format(key,
                                       val,
                                       list_choix))
                else:
                    if str(value).strip(' ') not in list_choix:
                        raise TelemacException(\
                           "In {}: \n".format(self.file_name)+
                           "The value for {} ({})is not among the choices: \n{}"\
                           .format(key,
                                   value,
                                   list_choix))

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
                        raise TelemacException(\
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
            for key in sorted(self.values.keys()):
                val = self.values[key]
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

    def write_fr_gb(self, output_dir=''):
        """
        Write an english and french version of the steering file

        @param output_dir (string) If given translated steering files are
        written into it otherwise they are written next to the steering file
        """
        with open(self.file_name, 'r') as f:
            cas_lines = f.readlines()

        core = []
        for cas_line in cas_lines:
            # ~~> scan through to remove all comments
            cas_line = cas_line.replace('"""', "'''").replace('"', "'")
            proc = re.match(KEY_COMMENT, cas_line+'/')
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

            # ~~> this is a must for multiple keywords on one line
            cas_stream = cas_line
            while cas_stream != '':
                proc = re.match(KEY_EQUALS, cas_stream)
                if not proc:
                    raise TelemacException(\
                        'Unhandled error\n    '\
                        'around there :'+cas_stream[:100])
                keyword = proc.group('key').strip()
                if keyword not in head:
                    break  # move on to next line
                # If just a value skipping
                if '=' not in head and ':' not in head:
                    break # move on to next line
                # If only part of a string value skipping
                if head.count("'") == 1 or head.count('"') == 1:
                    break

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
                    raise Exception('No value to keyword: '+keyword)
                while proc:
                    cas_stream = proc.group('after')
                    proc = re.match(VAL_EQUALS, cas_stream)

            # final append
            fr_lines.append(frline + tail)
            gb_lines.append(gbline + tail)

        # ~~ print FR and GB versions of the CAS file
        if output_dir != '':
            file_name = path.join(output_dir,
                                  path.basename(self.file_name))
        else:
            file_name = self.file_name
        base, ext = path.splitext(file_name)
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
                raise TelemacException(\
                        "keyword: {} not in dictionary".format(key))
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
            raise TelemacException(\
                    "keyword: {} not in dictionary".format(key))
        gb_key = self.dico.fr2gb.get(key, key)

        # Checking value type
        var_type = self.dico.data[gb_key]['TYPE']

        # Converting if ask for
        if convert:
            new_val = convert_to_type(var_type, val)
        else:
            new_val = val

        if not check_type(var_type, new_val):
            raise TelemacException(\
                    "Value to set on {} is not of type {} but of type {}"\
                    .format(key, var_type, type(new_val)))

        self.values[gb_key] = new_val

    def __str__(self):
        """ str function """
        string = "~~ " + self.file_name + "\n"
        string = "   Language: " + self.lang + "\n"
        for key in sorted(self.values.keys()):
            string += "{} = {}\n".format(key, self.values[key])
        string += "input files:\n"
        for key in self.in_files:
            string += "  " + self.values[key].strip("'") + "\n"
        string += "output files:\n"
        for key in self.out_files:
            string += "  " + self.values[key].strip("'") + "\n"

        return string
