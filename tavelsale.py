import random
import math

MAXCITIES = 100 # Habe es auf 100 gesetzt passend zur Population Erzeugung
MAXPOP = 400

def roundy(x):
    if x >= 0:
        return int(math.floor(x + 0.5001))
    else:
        return int(math.ceil(x - 0.5001))

class Individuum:
    tour = [] # Statische Variable für die Koordinaten

    @classmethod
    def set_tour(cls, t):
        cls.tour = t

    def __init__(self, init_random=True):
        self.cities = [0]*MAXCITIES
        self.fit = 0
        
        if init_random:
            # Erstelle eine zufällige Permutation von 0 bis MAXCITIES-1
            pool = list(range(MAXCITIES))
            random.shuffle(pool)
            self.cities = pool

    def crossover(self, partner):
        # Multi-Segment Crossover (Deine Idee)
        # Wir behalten zufällige Teile von uns selbst (self)
        # und füllen den Rest mit dem Partner auf.
        
        size = MAXCITIES
        child_cities = [-1] * size
        
        # 1. Bestimme, welche Indizes wir von SELF behalten wollen.
        # Wir wählen z.B. 2 bis 5 zufällige Segmente aus.
        num_segments = random.randint(2, 5)
        
        indices_to_keep = set()
        for _ in range(num_segments):
            start = random.randint(0, size - 2)
            length = random.randint(1, size // 5) # Segmente nicht zu lang machen
            end = min(start + length, size)
            for i in range(start, end):
                indices_to_keep.add(i)

        # 2. Kopiere die gewählten Städte von SELF an ihre Positionen
        # Wir merken uns auch, welche Städte wir schon haben (für schnelles Nachschlagen)
        cities_in_child = set()
        
        for i in indices_to_keep:
            city = self.cities[i]
            child_cities[i] = city
            cities_in_child.add(city)

        # 3. Fülle die Lücken (-1) mit Städten vom PARTNER
        # Dabei die Reihenfolge vom Partner beibehalten!
        partner_idx = 0
        for i in range(size):
            if child_cities[i] == -1:
                # Suche die nächste Stadt im Partner, die noch nicht im Kind ist
                while partner.cities[partner_idx] in cities_in_child:
                    partner_idx += 1
                
                city = partner.cities[partner_idx]
                child_cities[i] = city
                cities_in_child.add(city)

        # Gene übernehmen und Fitness neu berechnen
        self.cities = child_cities
        self.fit = self.fitness(Individuum.tour)

    def mutation(self, scale, frequency):
        # frequency bestimmt hier die Anzahl der Mutationen
        num_mutations = max(1, int(frequency))
        
        for _ in range(num_mutations):
            # Wir entscheiden zufällig zwischen Inversion (häufiger) und Swap (seltener)
            if random.random() < 0.8: 
                # --- INVERSION (2-opt move) ---
                # Wähle zwei Schnittpunkte
                i = random.randint(0, MAXCITIES - 2)
                j = random.randint(i + 1, MAXCITIES - 1)
                
                # Den Abschnitt zwischen i und j umdrehen
                # Python Slicing macht das sehr einfach: [::-1] dreht um
                self.cities[i:j+1] = self.cities[i:j+1][::-1]
            else:
                # --- SWAP (für Diversität) ---
                # Tauscht zwei zufällige Städte (gut gegen Stagnation)
                idx1 = random.randint(0, MAXCITIES - 1)
                idx2 = random.randint(0, MAXCITIES - 1)
                self.cities[idx1], self.cities[idx2] = self.cities[idx2], self.cities[idx1]

    def fitness(self, tour_coords):
        if not tour_coords: return 999999
        f = 0.0
        for i in range(MAXCITIES):
            idx_current = self.cities[i]
            idx_next = self.cities[(i+1) % MAXCITIES] # Zyklisch zurück zum Start
            
            c1 = tour_coords[idx_current]
            c2 = tour_coords[idx_next]
            
            dx = c1[0] - c2[0]
            dy = c1[1] - c2[1]
            f += math.sqrt(dx*dx + dy*dy)
        return f

    def __str__(self):
        # Zeigt nur die ersten 20 Städte als Vorschau
        return f"Tour Fit: {self.fit:.2f} | Start: {self.cities[:15]}..."

def mutparam(sc, fr, n, c):
    # Linearer Abfall
    factor = (c - n) / c
    s = sc * factor
    f = max(1.0, fr * factor) # Frequenz nicht unter 1 fallen lassen
    return (s,f)

class Population:
    def __init__(self, scale, frequency, mutafunc):
        self.popset = [None]*(MAXPOP*2)
        self.frequencyStart = frequency
        self.scaleStart = scale
        self.frequency = frequency
        self.scale = scale
        self.mutafunc = mutafunc

        # 1. Koordinaten generieren (z.B. Kreis oder Zufall)
        coords = []
        for i in range(MAXCITIES):
            # Zufällige Koordinaten 0..1000
            coords.append((random.randint(0, 1000), random.randint(0, 1000)))
        
        # WICHTIG: Koordinaten der Klasse Individuum bekannt machen
        Individuum.set_tour(coords)

        # 2. Startpopulation erzeugen
        for i in range(MAXPOP):  
            self.popset[i] = Individuum(init_random=True)

    def select_parent(self):
        # Tournament Selection ist oft besser für TSP, aber deine Logik geht auch
        # Hier deine gewichtete Zufallsauswahl (bevorzugt kleine Indizes = bessere Fitness)
        t = random.randint(0, MAXPOP*MAXPOP - 1)
        k = int(math.sqrt(t))
        # Sicherstellen, dass k im Rahmen bleibt (durch Rundung evtl knapp drüber)
        if k >= MAXPOP: k = MAXPOP - 1
        return self.popset[k]

    def crossing(self):
        # Elitism: Die erste Hälfte (Eltern) bleibt bestehen.
        # Wir erzeugen Kinder in der zweiten Hälfte.
        for i in range(MAXPOP):
            parent1 = self.select_parent()
            parent2 = self.select_parent()
            
            # Kind erstellen (leer/kopiert)
            child = Individuum(init_random=False)
            # WICHTIG: Gene kopieren, nicht Referenz!
            child.cities = parent1.cities.copy()
            
            # Crossover anwenden
            child.crossover(parent2)
            
            # Kind in die zweite Hälfte der Population schreiben
            self.popset[MAXPOP + i] = child

    def mutating(self):
        # Nur die Kinder mutieren (Index MAXPOP bis Ende)
        for i in range(MAXPOP, 2*MAXPOP):
            self.popset[i].mutation(self.scale, self.frequency)

    def selection(self):
        # Sortieren nach Fitness (kleiner ist besser bei TSP Distanz)
        # Entferne None Werte falls vorhanden
        valid_pop = [p for p in self.popset if p is not None]
        valid_pop.sort(key=lambda x: x.fit)
        
        # Die besten MAXPOP überleben
        self.popset = valid_pop[:MAXPOP*2] # Array Größe beibehalten
        # (Eigentlich reicht es, die Liste zu sortieren, da wir eh immer 
        # die ersten MAXPOP als Eltern nehmen)

    def evolve(self, count):
        for i in range(count):
            self.crossing()
            self.mutating()
            self.selection()
            
            self.scale, self.frequency = self.mutafunc(self.scaleStart, self.frequencyStart, i, count)
            
            if i % 10 == 0: # Nicht jede Runde printen
                best = self.popset[0]
                median = self.popset[MAXPOP//2]
                print(f"Gen {i}: Best {best.fit:.1f} | Median {median.fit:.1f}")

if __name__ == "__main__":
    print("Starte TSP Evolution...")
    p = Population(1.0, 5.0, mutparam)
    p.evolve(500)
    print("Beste gefundene Lösung:")
    best = p.popset[0]
    print(best)
    print(f"Fitness: {best.fit:.2f}")
