r"""@author TELEMAC-MASCARET Consortium
    @brief
"""
from formats.SELAFINS import SELAFINS
class DumpSelafin(SELAFINS):
    """
    @brief
    """
    # ~~> Standard SELAFINS file
    # def __init__(self,f):
    #   SELAFINS.__init__(self,f)

    def add(self, slf):
        if self.slf is None:
            self.slf = slf
        self.slfs.append(slf)
        self.suite = self.isSuite()  # True if there is only one slf
        self.merge = self.isMerge()  # True if there is only one slf
