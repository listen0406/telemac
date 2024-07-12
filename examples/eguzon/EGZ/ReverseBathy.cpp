#include <fstream>
#include <iostream>
#include <sstream>
#include <string>
#include <vector>

// pour compiler : g++ -std=c++11 CleanCsv.cpp -o clean

void ReadBathy(const char* filename);

int main(){
    
    ReadBathy("./Eguzon_Bathy.xyz");
    return 1;   
}

void ReadBathy(const char* filename){

    std::ifstream file(filename);              // fichier à nettoyer 
    std::ofstream Cleanfile("./Eguzon_bathy_reverse.xyz");  // fichier nettoyé 
    
    std::string coordX, coordY, value;
    
    double x, y, v;
    
    // le header X Y Z
    std::getline (file, coordX,'\t');    
    std::getline (file, coordY,'\t');
    std::getline (file, value,'\n');
    
    // on recopie le header
    Cleanfile << coordX << " " << coordY << " " << value << std::endl;
    
    // les données 
    std::getline (file, coordX,' ');    
    std::getline (file, coordY,' ');
    std::getline (file, value,'\n');
    std::cout << "coordX = " << coordX  << "coordY = " << coordY << "value = " << std::endl;
    /*
    while(!value.empty()){
        
        v = std::stod(value);
        std::cout << "v=" << -v << std::endl;
        Cleanfile << coordX << " " << coordY << " " << -v << std::endl;
        
        std::getline (file, coordX,' ');    
        std::getline (file, coordY,' ');
        std::getline (file, value,'\n');
        
    }
    */
    std::cout << "\t-> fichier écrit ! \n" << std::endl;
    
    file.close();
    Cleanfile.close();
    
}

