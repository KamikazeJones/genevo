import random
import math

MAXPOP = 500

def roundy(x):
    if x >= 0:
        return int(math.floor(x + 0.5001))
    else:
        return int(math.ceil(x - 0.5001))

class Individuum:
    def __init__(self):
        self.multab = [0.0]*100
        for i in range(0,100):
            self.multab[i] = random.randint(0,1000)/10.0
        self.fit = self.fitness()         

    def crossover(self, partner):
        
        for y in range(0,10):
            c = random.randint(0,1)
            t = random.randint(0,1)
            if c < 1:    
                if t < 1:
                    for i in range(0,10): # Zeilenweise tauschen
                        self.multab[y*10+i] = partner.multab[y*10+i]
                else:
                    for i in range(0,10): # Spaltenweise tauschen
                        self.multab[i*10+y] = partner.multab[i*10+y]

        self.fit = self.fitness()    

    def mutation(self, scale, frequency):
        for i in range(0, roundy(frequency+0.5)):
            x = random.randint(0,99)
            y = random.randint(0,1)
            if y < 1:
                y = -1
            delta = random.randint(0,roundy(scale * 10)) / 10.0
            self.multab[x] += y*delta
        self.fit = self.fitness()

    def fitness(self):
        f = 0
        for y in range(0,10):
            for x in range (0,10):
                v = self.multab[y*10+x] - ((x+1) * (y+1))
                f += v*v
        return f

    def __str__(self):
        s = ""
        for y in range(0,10):
            for x in range (0,10):
                v = self.multab[y*10+x]
                d = abs(roundy(v)-(x+1)*(y+1))
                s += f" |{v:4.1f}/{roundy(v):2d}/{d:1d}"
            s += "\n"
        return s

def mutparam(sc, fr, n, c):
    s = sc * (c-n)/c
    f = fr * (c-n)/c
    return (s,f)
    # return(sc, fr)

class Population:
    def __init__(self, scale, frequency, mutafunc):
        self.popset = [None]*(MAXPOP*2)
        self.frequencyStart = frequency
        self.scaleStart = scale
        self.frequency = frequency
        self.scale = scale
        
        self.mutafunc = mutafunc
        for i in range(0,MAXPOP):  
            self.popset[i] = Individuum()

    def select_parent(self):
        t = random.randint(0,MAXPOP*MAXPOP-1)
        k = int(math.pow(t, 1/2))
        return self.popset[k]

    def crossing(self):
        for i in range(0,MAXPOP):
            parent = self.select_parent()
            partner = self.select_parent()
            # create a new child (deep copy of parent's genes) and apply crossover
            child = Individuum()
            child.multab = parent.multab.copy()
            child.crossover(partner)
            self.popset[MAXPOP + i] = child

    def mutating(self):
        # mutate only the offspring (second half) so parents (elites) remain unchanged
        for i in range(MAXPOP,2*MAXPOP):
            x = self.popset[i]
            x.mutation(self.scale, self.frequency)
            
    def selection(self):
        self.popset.sort(key = lambda x: x.fit)

    def evolve(self, count):
        for i in range(0,count):
            self.crossing()
            self.mutating()
            self.selection()
            self.scale, self.frequency = self.mutafunc(self.scaleStart, self.frequencyStart,i,count)
            print("===============")
            print(f"{self.scale},{self.frequency}")
            print(self.popset[0].fit, self.popset[MAXPOP//2].fit, self.popset[MAXPOP-1].fit)
            

if __name__ == "__main__":
    for i in range(0,1):
        print("===============")
        print(f"Run {i+1}:")
        p = Population(6,2,mutparam)
        p.evolve(600)
        print("Best solution:")
        x = p.popset[0]
        print(x)
        print(x.fit, p.popset[10].fit)
