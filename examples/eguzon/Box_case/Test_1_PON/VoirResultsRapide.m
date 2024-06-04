

clear all
close all

NameSave='SimTestError'; 
% File does not read date correctly, do it by hand...
DateIn=datenum(2006,09,01,00,00,00);  % 01/07/2007

%% Files of Telemac 3D and 2D 

File3D='r3d_aed2_PON.slf'  %% Fichier de Resultats Telemac à modifier %%%%
File2D='r2d_aed2_PON.slf'

%% Load Stations


m = telheadr(File3D);
m = telstepr(m,1);

n = telheadr(File2D);
n = telstepr(m,1);

Centro=[0.5 0.5]; %% Point central
    Dist=((n.XYZ(:,1)-Centro(1)).^2+(n.XYZ(:,2)-Centro(2)).^2).^0.5;
    PProche=find(Dist==min(Dist),1);
    NumeroPoint=PProche;

    Dist=((m.XYZ(:,1)-Centro(1)).^2+(m.XYZ(:,2)-Centro(2)).^2).^0.5;
    PProche=find(Dist==min(Dist));
    NStation3D=PProche;

%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

m = telheadr(File3D);

PourUnique=((m.XYZ(:,1)).^2+(m.XYZ(:,2)).^2).^0.5;
[AUnique,bUnique,cUnique]=unique(PourUnique);

[AFace,bFace,cFace]=unique(m.IKLE);

INFILE = m.filename;
[PATHSTR,NAME,EXT] = fileparts(INFILE);

% create an averaging array
AVGARRAY = repmat(0,size((m.RESULT)));

fprintf('\nNumber of timesteps: %d\n',m.NSTEPS)
fprintf('Current timestep: %10d',0)

for i=1:m.NSTEPS;
    
%    ALire=timeStepIni+i-1;   
    fprintf('\b\b\b\b\b\b\b\b\b\b%10d',i);
    % read the timestep
    m = telstepr(m,i);

%     for j=1:length(AUnique);  
% 
%     AA=find(m.XYZ(:,1)==m.XYZ(bUnique(j),1) & m.XYZ(:,2)==m.XYZ(bUnique(j),2));
%     
%    
%     TAll(i,:,i)=m.RESULT(AA,6);
%     SalAll(i,:,i)=m.RESULT(AA,7);
%     
%     end
  
       
Ele(:,i)=m.RESULT(NStation3D,1);
VelU(:,i)=m.RESULT(NStation3D,2);
VelV(:,i)=m.RESULT(NStation3D,3);
VelW(:,i)=m.RESULT(NStation3D,4);
Temp(:,i)=m.RESULT(NStation3D,5);
Oxy(:,i)=m.RESULT(NStation3D,6);
NH4(:,i)=m.RESULT(NStation3D,7);
NO3(:,i)=m.RESULT(NStation3D,8);
PO4(:,i)=m.RESULT(NStation3D,9);
POC(:,i)=m.RESULT(NStation3D,10);
DON(:,i)=m.RESULT(NStation3D,11);
PON(:,i)=m.RESULT(NStation3D,12);
DOP(:,i)=m.RESULT(NStation3D,13);
POP(:,i)=m.RESULT(NStation3D,14);

    
dnum_AR(i)=DateIn+((i-1)*m.DT/(24*60*60));
end

%% Extract SA3
depth=mean((Ele(:,:)),2);

%% 

figure
contourf(dnum_AR,depth,Temp)
legend('Temp')
colorbar
datetick('x')
figure
contourf(dnum_AR,depth,Oxy)
legend('Oxygene')
colorbar
datetick('x')

figure
contourf(dnum_AR,depth,PON)
legend('PON')
colorbar
datetick('x')
figure
contourf(dnum_AR,depth,DON)
legend('DON')
colorbar
datetick('x')
figure
contourf(dnum_AR,depth,NH4)
legend('NH4')
colorbar
datetick('x')


% load TempRef
% load TempRefMal
% 
% figure
% plot(dnum_Ref,Temp_Ref(end,:))
% hold on
% plot(dnum_RefMal,Temp_RefMal(end,:),'g')
% plot(dnum_AR,Temp_SA3(end,:),'r')
% 
% plot(dnum_Ref,Temp_Ref(end,:),'.')
% plot(dnum_RefMal,Temp_RefMal(end,:),'og')
% plot(dnum_AR,Temp_SA3(end,:),'.r')
% datetick('x')
% 
% legend('TRef','TRefMal','TSim')
% xlabel('date','FontSize',12)
% ylabel('Temp Surf SA3','FontSize',12)

%% Crear Referencia 1 a partir de la simulacion run1


