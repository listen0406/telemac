r"""@author TELEMAC-MASCARET Consortium

     @brief
"""

class Quiver(object):
    """
    @brief Class where we store all the parameter for quiver
    """
    vector_dict = ['units', 'angles', 'scale', 'scale_units', 'width',
                   'headwidth', 'headlength', 'headaxislength', 'minshaft',
                   'minlength', 'pivot', 'color', 'cmap']
    key_dict = ['key_x', 'key_y', 'key_length', 'key_label', 'labelpos',
                'coordinates', 'key_color']

    def __init__(self, deco_user):
        """
        @param deco_user:
        """
        self.paramQuiver = {}
        self.paramKey = {}
        self.val_Key = {'X': 0.8, 'Y': 0.05, 'U': 1.0, 'label': ''}
        self.key = False
        self.get_param(deco_user)

    def get_param(self, deco_user):
        """
        Get all parameter for the quiver
        @param deco_user:
        @return:
        """
        if 'key' in deco_user.keys():
            try:
                deco_user['key'] = eval(deco_user['key'])
            except:
                None
            if deco_user['key']:
                self.key = True
        for key in deco_user:
            if key in Quiver.vector_dict:
                if key == ('scale' or 'width' or \
                           'headwidth' or 'headlength' or
                           'headaxislength' or 'minshaft' or 'minlength' or
                           'linewidths'):
                    self.paramQuiver[key] = float(deco_user[key])
                else:
                    self.paramQuiver[key] = deco_user[key]
            elif key in Quiver.key_dict:
                if key == 'key_x':
                    self.val_Key['X'] = float(deco_user[key])
                elif key == 'key_y':
                    self.val_Key['Y'] = float(deco_user[key])
                elif key == 'key_length':
                    self.val_Key['U'] = float(deco_user[key])
                elif key == 'key_label':
                    self.val_Key['label'] = deco_user[key]
                elif key == 'key_color':
                    self.paramKey['color'] = deco_user[key]
                else:
                    try:
                        self.paramKey[key] = eval(deco_user[key])
                    except:
                        self.paramKey[key] = deco_user[key]

    def set_quiver(self, ax, x, y, u, v):
        """
        Add quiver in the figure
        @param ax:
        @param x:
        @param y:
        @param u:
        @param v:
        @return:
        """
        cs = ax.quiver(x, y, u, v, **self.paramQuiver)
        if self.key:
            ax.quiverkey(cs, self.val_Key['X'], self.val_Key['Y'],
                         self.val_Key['U'], self.val_Key['label'],
                         **self.paramKey)
