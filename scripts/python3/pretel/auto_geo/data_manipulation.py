"""
Created on Mon Mar  15 11:30:15 2021

@author: Lucie Mesquita, EDF

Functions to load data :
    > From an excel file
"""
# =============== Libraries ===============
# Excel handling
import openpyxl as pyxl


# =========================================

def load_data_excel(file, sheet, column, row, n_col, n_sections):
    """
    Load data from an excel file from 1 or 2 columns

    Parameters
    ----------
    file : str
        File path and name
    sheet : str
        Sheet name
    column : upper case chr
        Starting column name
    row : int
        Starting row number for data (no headings)
    n_col : {1, 2}
        Number of columns
    n_sections : int
        Number of sections to check the data with

    Returns
    -------
    imported_data : list
        List of imported data, size = (n_sections * n_col, 1)

    Raises
    ------
    ValueError :
        The sheet name does not appear in the file
        The excel data does not have the same length as 'n_sections'
    """

    workbook = pyxl.load_workbook(file, data_only=True)  # Load excel file
    if sheet not in workbook.sheetnames:  # Check sheet name
        raise ValueError(f'No {sheet} in that file, check the spelling')
    sheet = workbook[sheet]  # Access the sheet

    imported_data = []  # Initialize array
    min_col = -25
    for letter in column:  # Handle 'AB' columns
        min_col += 25
        min_col += ord(letter.lower()) - 96  # Convert to letter number (A=1)
    max_col = min_col + n_col - 1
    end_file = False  # Stop at first empty cell
    for row in sheet.iter_rows(min_row=row, min_col=min_col,
                               max_col=max_col,
                               values_only=True):
        if end_file:
            break  # No need to go further
        for cell in row:
            if cell is None:  # We stop at the first empty cell
                end_file = True  # It's over
                break  # We stop at the first empty cell
            imported_data.append(cell)
    n_rows = len(imported_data) / n_col
    if n_rows != n_sections:  # Check number of rows = number of profiles
        raise ValueError('Not the same length as the number of sections')
    del workbook
    if n_col == 2:
        # We imported row by row and want it sorted [column1, column2] so :
        imported_data = imported_data[::2] + imported_data[1::2]
    return imported_data


# === Test part ===
if __name__ == '__main__':
    print('Test of : load_data_excel')
    file = '/home/e30181/PYTHOON/courlis_on_stage/geo_generation/Example' \
           '/unittest/heigths.xlsx'
    H1 = load_data_excel(file, 'Sheet1', 'A', 2, 1, 4)
    H = load_data_excel(file, 'Sheet1', 'A', 2, 2, 4)
    sol = [1, 2, 3, 4, 5, 6, 7, 8]
    sol1 = [1, 2, 3, 4]
    print(f'Loaded : {H1}')
    if H1 != sol1:
        print('WRONG IMPORT OF FIRST COLUMN')
        print(f'The solution was : {sol1}\n')
    print(f'Loaded 2 columns : {H}')
    if H != sol:
        print('WRONG IMPORT')
        print(f'The solution was : {sol}\n')
