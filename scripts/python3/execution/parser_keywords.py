r"""@ brief Parser for the keywords
"""
from __future__ import print_function
# _____             ___________________________________________________
# ____/ Imports /__________________________________________________/
#
# ~~> dependencies towards standard python
import re
# ~~> dependencies towards other pytel/modules
from utils.files import get_file_content, put_file_content

# _____                    ______________________________________________
# ____/ Instructions /_____________________________________________/
#


# _____                      ____________________________________________
# ____/ Keyword parse  /___________________________________________/
#

KEY_COMMENT = re.compile(r"(?P<before>([^'/]*'[^']*'[^'/]*|[^/]*)*){1}(?P<after>.*)", re.I)
CONTINUED = re.compile(r"(?P<before>[^']*)(?P<after>'[^']*)\s*\Z", re.I)
EMPTY_LINE = re.compile(r'\s*\Z', re.I)

ENTRY_QUOTE = re.compile(r'(?P<before>[^\'"]*)(?P<after>.*)\s*\Z', re.I)
EXIT_SQUOTE = re.compile(r"'(?P<before>(.*?[^']+|))'(?P<after>[^']+.*)\s*\Z", re.I)
EXIT_DQUOTE = re.compile(r'"(?P<before>(.*?[^"]+|))"(?P<after>[^"]+.*)\s*\Z', re.I)

KEY_NONE = re.compile(r'\s*(?P<key>&\w*)\s+(?P<after>.*)', re.I)
KEY_EQUALS = re.compile(r'(?P<key>[^=:]*)(?P<after>.*)', re.I)
VAL_EQUALS = re.compile(r"[=:;]\s*(?P<val>('.*?'|[^\s;']*))\s*(?P<after>.*)", re.I)

KEY_WORD = r'\s*(?P<this>(%s))\s*(?P<after>.*)\s*\Z'
VAL_WORD = r"\s*[=:;]\s*(?P<this>('.*?'|%s))\s*(?P<after>.*)\s*\Z"

DICO_KEYS = ['AIDE',
             'AIDE1',
             'APPARENCE',
             'CHOIX',
             'CHOIX1',
             'COMPORT',
             'COMPOSE',
             'CONTROLE',
             'DEFAUT',
             'DEFAUT1',
             'INDEX',
             'MNEMO',
             'NIVEAU',
             'NOM',
             'NOM1',
             'RUBRIQUE',
             'RUBRIQUE1',
             'TAILLE',
             'TYPE',
             'SUBMIT']
# _____                 ________________________________________________
# ____/ CAS FILES  /_______________________________________________/
#
def scan_cas(lines):
    """
    Parse a Telemac steering file

    @param (list) List of the lines of the steering file

    @return (list) The simplified steering file (without comments)
    @return (list, list) (list of keys, list of values)
    """
    keylist = []
    vallist = []
    # ~~ clean ending empty lines
    lines = (''.join(lines).rstrip('\n ')).split('\n')
    # ~~ clean lines' endings
    core = []
    for line in lines:
        proc = re.match(KEY_NONE, line)
        if proc:
            line = line.lstrip()
        core.append(line.rstrip(' '))
    lines = core

    # ~~ clean comments
    core = []
    for i in range(len(lines)):
        line = lines[i].replace('"""', "'''")\
                       .replace('"', "'")\
                       .replace("''", '"')
        proc = re.match(KEY_COMMENT, line+'/')
        line = proc.group('before').strip() + ' '
        proc = re.match(EMPTY_LINE, line)
        if not proc:
            core.append(line)
    cas_stream = (' '.join(core))
    # ~~ clean values to keep only the keys
    while cas_stream != '':
        # ~~ non-key
        proc = re.match(KEY_NONE, cas_stream)
        if proc:
            cas_stream = proc.group('after')
            keylist.append(proc.group('key').strip())
            vallist.append([''])
            continue
        # ~~ key
        proc = re.match(KEY_EQUALS, cas_stream)
        if not proc:
            raise Exception([\
                      {'name':'scan_cas',
                       'msg':'... hmmm, did not see this one coming ...\n    '\
                             'around there :'+cas_stream[:100]}])
        keyword = proc.group('key').strip()
        cas_stream = proc.group('after')    # still hold the separator
        # ~~ val
        proc = re.match(VAL_EQUALS, cas_stream)
        if not proc:
            raise Exception([{'name':'scan_cas',
                              'msg':'no value to keyword '+keyword}])
        val = []
        while proc:
            if proc.group('val') == '"':
                val.append('')
            else:
                val.append(proc.group('val').replace("'", ''))
            cas_stream = proc.group('after')    # still hold the separator
            proc = re.match(VAL_EQUALS, cas_stream)
        if keyword in keylist:
            vallist[keylist.index(keyword)] = val
        else:
            keylist.append(keyword)
            vallist.append(val)

    return lines, (keylist, vallist)

def read_cas(cas, dico, frgb):
    """
    Fully read a steering file completing keyword with the dictionary

    @param cas (tuple) Result of scan_cas
    @param dico (dict) contains the dictionary informations
    @param frgb (dict) Translastion for keyword
    """

    vint = re.compile(r'(-)?\d+\Z')
    vflt = re.compile(r'(-)?\d*(|\.)\d*([dDeE](\+|\-)?\d+|)\Z')
    lines, keywords = cas
    keylist, vallist = keywords
    for key, value in zip(keylist, vallist):
        keyword = key
        if keyword[0] == '&':
            continue
        if keyword not in dico:
            if keyword not in frgb['GB']:
                raise Exception([\
                     {'name':'read_cas',
                      'msg':'... could not find the following keyword in the '
                            'selected dictionary file: '+key+\
                            '\n      ~> you may not be running the '
                            'code associated '\
                            'to your CAS file.'}])
            keyword = frgb['GB'][keyword]
        if dico[keyword]['TYPE'][0] in ['LOGIQUE', 'LOGICAL']:
            vals = []
            for val in value:
                if val.upper() in ['YES', 'Y', 'TRUE', 'OUI', 'O', 'VRAI']:
                    vals.append('TRUE')
                elif val.upper() in ['NO', 'N', 'FALSE', 'NON', 'N', 'FAUX']:
                    vals.append('FALSE')
                else: raise Exception([\
                          {'name':'read_cas',
                           'msg':'... I am looking for a LOGICAL but found an '\
                                 'inapropriate value set for keyword: '+key}])
            vallist[keylist.index(key)] = vals
        elif dico[keyword]['TYPE'][0] in ['ENTIER', 'INTEGER']:
            vals = []
            for val in value:
                if re.match(vint, val):
                    vals.append(int(val))
                else:
                    raise Exception([\
                            {'name':'read_cas',
                             'msg':'... I am looking for an INTEGER but found '
                                   'an inapropriate value set for keyword: '+
                                   key}])
            vallist[keylist.index(key)] = vals
        elif dico[keyword]['TYPE'][0] in ['REEL', 'REAL']:
            vals = []
            for val in value:
                if re.match(vflt, val.lower().replace('d', 'e')):
                    vals.append(val)
                else:
                    raise Exception([\
                          {'name':'read_cas',
                           'msg':'... I am looking for an FLOAT but found an '\
                                 'inapropriate value set for keyword: '+key}])
            vallist[keylist.index(key)] = vals
        else:
            vals = []
            for val in value:
                vals.append(repr(val.replace('"', "''")).replace('"', "'"))
            vallist[keylist.index(key)] = vals

    return lines, (keylist, vallist)


def rewrite_cas(cas):
    """
    Dump of the result of scan_cas

    @param (t-uple) Result of scan cas

    @return (list) List of the lines to write
    """

    lines = []
    for key, vals in zip(*cas[1]):
        if vals == []:
            raise Exception([\
                    {'name':'rewrite_cas',
                     'msg':'... inapropriate value set for keyword: '+key}])

        # ~~~> Special keys starting with '&'
        if key[0] == '&':
            line = ''
            lcur = key
        # ~~~> Check if final size more than 72 characters
        elif len(' ' + key + ' : ' + str(vals[0])) < 73:
            line = ''
            lcur = ' ' + key + ' : ' + str(vals[0])
        else:
            line = ' ' + key + ' :\n'
            if len('    ' + str(vals[0])) < 73:
                lcur = '    ' + str(vals[0])
            else:
                lcur = '\n' + format72(str(vals[0]))
        for val in vals[1:]:
            if len(lcur + ';'+str(val)) < 72:
                lcur = lcur + ';'+str(val)
            else:
                if len(lcur) < 72:
                    line = line + lcur + ';\n'
                    lcur = '    '+str(val)
                else:
                    print('... warning: CAS file cannot read this value: '+lcur)
        lines.append(line+lcur)

    lines.append('')
    return lines

def translate_cas(cas, frgb):
    """
    Write an englihs and french version of a given steering file

    @param cas (string) Name of the steering file
    @param frgb (dict) Contains the keyxord in french/english

    @return (tuple) (name of the french version, name of the english version)
    """
    cas_lines = get_file_content(cas)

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
    for i in range(len(cas_lines)):

        # ~~> split comments
        cas_lines[i] = cas_lines[i].replace('"""', "'''").replace('"', "'")
        proc = re.match(KEY_COMMENT, cas_lines[i]+'/')
        head = proc.group('before').strip()
        tail = proc.group('after').rstrip('/').strip()  # /!\ is not translated
        # ~~ special keys starting with '&'
        proc = re.match(KEY_NONE, head+' ')
        if proc:
            head = ''
            tail = cas_lines[i].strip()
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
            if keyword.upper() in frgb['GB']:
                frline = frline.replace(keyword, frgb['GB'][keyword], 1)
            if keyword.upper() in frgb['FR']:
                gbline = gbline.replace(keyword, frgb['FR'][keyword], 1)

            # ~~> look for less obvious keywords
            cas_stream = proc.group('after')    # still hold the separator
            proc = re.match(VAL_EQUALS, cas_stream)
            if not proc:
                raise Exception([{'name':'translate_cas',
                                  'msg':'no value to keyword: '+keyword}])
            while proc:
                cas_stream = proc.group('after')    # still hold the separator
                proc = re.match(VAL_EQUALS, cas_stream)

        # final append
        if frline != '':
            frline = ' ' + frline
        fr_lines.append(frline + tail)
        if gbline != '':
            gbline = ' ' + gbline
        gb_lines.append(gbline + tail)

    # ~~ print FR and GB versions of the CAS file
    put_file_content(cas+'.fr', fr_lines)
    put_file_content(cas+'.gb', gb_lines)

    return cas+'.fr', cas+'.gb'

# _____                  _______________________________________________
# ____/ DICO FILES  /______________________________________________/
#
#   keywords.keys() are in French. dico provides you with the translation
def scan_dico(dico_file):
    """
    Scan a Telemac dictionarry

    @param dico_file (string) Name of the dictionary

    @return (tuple) (dict containing dictionry info, keywords)
    """
    keylist = []
    dico_lines = get_file_content(dico_file)
    # ~~ buddle continuations (long strings) and remove comments and empty lines
    core = []
    i = -1
    while i < len(dico_lines) - 1:
        i = i + 1
        line = ''
        l = dico_lines[i].strip()
        if l.strip()[0:1] == '/':
            continue
        proc = re.match(EMPTY_LINE, l)
        if proc:
            continue
        proc = re.match(KEY_NONE, l)
        if proc:
            continue
        proc = re.match(ENTRY_QUOTE, l)
        line = proc.group('before')
        l = proc.group('after')
        while l != '':
            if l[0:1] == '"':
                proc = re.match(EXIT_DQUOTE, l+' ')
                if proc:
                    line += "'" + proc.group('before').replace("'", '"') + "'"
                    proc = re.match(ENTRY_QUOTE, proc.group('after').strip())
                    line += proc.group('before')
                    l = proc.group('after').strip()
                    print('> '+l)
                else:
                    i = i + 1
                    l = l.strip() + ' ' + dico_lines[i].strip()
            elif l[0:1] == "'":
                proc = re.match(EXIT_SQUOTE, l+' ')
                if proc:
                    line += "'" + proc.group('before').replace("'", '"') + "'"
                    proc = re.match(ENTRY_QUOTE, proc.group('after').strip())
                    line += proc.group('before')
                    l = proc.group('after').strip()
                else:
                    i = i + 1
                    l = l.strip() + ' ' + dico_lines[i].strip()
        core.append(line)
    dico_stream = (' '.join(core)).replace('  ', ' ').replace('""', '"')
    # ~~ clean values to keep only the keys
    while dico_stream != '':
        # ~~ non-key
        proc = re.match(KEY_NONE, dico_stream)
        if proc:
            dico_stream = proc.group('after')
            continue
        # ~~ key
        proc = re.match(KEY_EQUALS, dico_stream)
        if not proc:
            break
        keyword = proc.group('key').strip()
        if keyword not in DICO_KEYS:
            raise Exception(\
                    'unknown key {} {} {}'.format(keyword, proc.group('after'),
                                                  dico_stream))

        dico_stream = proc.group('after')    # still hold the separator
        # ~~ val
        proc = re.match(VAL_EQUALS, dico_stream)
        if not proc:
            raise Exception('no value to keyword '+keyword)
        val = []
        while proc:
            if proc.group('val')[0] == "'":
                val.append(proc.group('val')[1:len(proc.group('val'))-1])
            else:
                val.append(proc.group('val'))
            dico_stream = proc.group('after')    # still hold the separator
            proc = re.match(VAL_EQUALS, dico_stream)
        keylist.append([keyword, val])
    # ~~ sort out the groups, starting with 'NOM'
    dico = {'FR':{}, 'GB':{}, 'DICO':dico_file}
    keywords = {}
    while keylist != []:
        if keylist[0][0] != 'NOM' and keylist[1][0] != 'NOM1':
            raise Exception('could not read NOM or NOM1 '
                            'from {}'.format(keylist[0][1]))
        dico['FR'].update({keylist[0][1][0].replace('"', "'"):\
                                      keylist[1][1][0].replace('"', "'")})
        dico['GB'].update({keylist[1][1][0].replace('"', "'"):\
                                      keylist[0][1][0].replace('"', "'")})
        key = keylist[0][1][0].replace('"', "'")
        words = {}
        words = {'NOM':keylist[0][1]}
        keylist.pop(0)
        while keylist != []:
            if keylist[0][0] == 'NOM':
                break
            words.update({keylist[0][0]:keylist[0][1]})
            keylist.pop(0)
        keywords.update({key:words})

    return dico, keywords

def get_io_files_submit(frgb, dico):
    """
    get_io_files_submit returns both French and English keys + SUBMIT actions
    """
    in_files = {}
    out_files = {}
    for key in dico:
        if 'SUBMIT' in dico[key]:
            if 'LIT' in dico[key]['SUBMIT'][0]:
                in_files.update({key:dico[key]['SUBMIT'][0]})
                in_files.update({frgb['FR'][key]:dico[key]['SUBMIT'][0]})
                # File can be both read and write
                if 'ECR' in dico[key]['SUBMIT'][0]:
                    out_files.update({key:dico[key]['SUBMIT'][0]})
                    out_files.update({frgb['FR'][key]:dico[key]['SUBMIT'][0]})
            elif 'ECR' in dico[key]['SUBMIT'][0]:
                out_files.update({key:dico[key]['SUBMIT'][0]})
                out_files.update({frgb['FR'][key]:dico[key]['SUBMIT'][0]})
            else:
                if 'void' not in dico[key]['SUBMIT'][0]:
                    raise Exception('... hmm, this is embarrassing. '\
                            'I do not know what to do with {}'.format(key))

    return in_files, out_files

def get_key_word(key, cas, dico, frgb):

    value = []
    defaut = []
    keyl, vall = cas[1]
    if key in frgb['GB']:
        defaut = dico[frgb['GB'][key]].get('DEFAUT1', "")
        if key in keyl:
            value = vall[keyl.index(key)]
        elif frgb['GB'][key] in keyl:
            value = vall[keyl.index(frgb['GB'][key])]
    if key in frgb['FR']:
        defaut = dico[key].get('DEFAUT', "")
        if key in keyl:
            value = vall[keyl.index(key)]
        elif frgb['FR'][key] in keyl:
            value = vall[keyl.index(frgb['FR'][key])]

    return value, defaut

def get_submit_word(key, cas, in_files, out_files):

    value = []
    keyl, vall = cas[1]
    for i in in_files:
        if key == in_files[i].split(';')[1]:
            if i in keyl:
                value = vall[keyl.index(i)]
    for i in out_files:
        if key == out_files[i].split(';')[1]:
            if i in keyl:
                value = vall[keyl.index(i)]

    return value

def get_cas_lang(cas, frgb):
    # ~~> add DICTIONARY and STEERING FILE to the CAS file
    lang = 1
    key = cas[1][0]
    # Look to find the first key that is different in both language
    i = 0
    while key[i][0] == '&' or \
        (key[i] in frgb['FR'] and key[i] in frgb['GB']):
        i += 1
    if key[i] not in frgb['FR']:
        lang = 2

    return lang

def set_key_value(key, cas, frgb, value):
#~ detail:
#~+    maintains both the list of key / value and the lines
#~+        from the original file.
#~+    add new key at the end of lines just in case the key exists already
#~+        but in anycase, before $FIN
#~assumption:
#~+    single value is assumed at this stage
#
    lines, keys = cas
    lang = get_cas_lang(cas, frgb)
    if key in frgb['GB'] and lang == 1:
        key = frgb['GB'][key]
    if key in frgb['FR'] and lang == 2:
        key = frgb['FR'][key]
    keyl, vall = keys
    # ~~> Identify where is &FIN for possible insertion of new key before it
    try:
        for j, line in enumerate(lines):
            if '&FIN' in line.strip():
                jndex = j
        kndex = keyl.index('&FIN')
    except Exception:
        jndex = len(lines)
        kndex = len(keyl)
    # English keys
    if key in frgb['GB']:
        if key in keyl:
            vall[keyl.index(key)] = [value]
            lines.insert(jndex, format72(key+' : '+str(value)))
        elif frgb['GB'][key] in keyl:
            vall[keyl.index(frgb['GB'][key])] = [value]
            lines.insert(jndex, format72(frgb['GB'][key]+' : '+str(value)))
        else:
            keyl.insert(kndex, key)
            vall.insert(kndex, [value])
            lines.insert(jndex, format72(key+' : '+str(value)))
    # French keys
    if key in frgb['FR']:
        if key in keyl:
            vall[keyl.index(key)] = [value]
            lines.insert(jndex, format72(key+' : '+str(value)))
        elif frgb['FR'][key] in keyl:
            vall[keyl.index(frgb['FR'][key])] = [value]
            lines.insert(jndex, format72(frgb['FR'][key]+' : '+str(value)))
        else:
            keyl.insert(kndex, key)
            vall.insert(kndex, [value])
            lines.insert(jndex, format72(key+' : '+str(value)))

    return lines, (keyl, vall)
# _____                 ________________________________________________
# ____/ SPECIFICS  /_______________________________________________/
#
def format72(value):
    """
    Adapt string to fit on a 72 line

    @param value (string) The string to adapt

    @param (string) The updated string
    """

    val72 = ''
    for i in range(int(len(value)/71)+1):
        val72 = val72 + (value+71*' ')[71*i:71*i+71] + '\n'

    return val72.rstrip()

# _____                 ________________________________________________
# ____/ MAIN CALL  /_______________________________________________/
#

__author__ = "Sebastien E. Bourban; Noemie Durand"
__date__ = "$19-Jul-2010 08:51:29$"

